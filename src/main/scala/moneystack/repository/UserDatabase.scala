package moneystack.repository

import zio.*

import moneystack.repository.codecs.given
import resourceserver.infra.PostgresDatabase
import resourceserver.model.jose.Subject
import com.augustnagro.magnum.{sql, DbCon, DbTx}

/**
  * The only way to the database for the repositories. Each call says for which user it is, and
  * PostgreSQL then shows and changes only rows that this user may see or change (row-level
  * security, `V41__row_level_security.sql`). It is a second safeguard: the queries check it
  * themselves too.
  *
  * A failure of the database is a defect, because no caller can do anything about it.
  */
final class UserDatabase private (
    postgresDatabase: PostgresDatabase,
    currentRequest: FiberRef[Option[KeyedRequest]]
) {

  import UserDatabase.*

  /**
    * All statements are committed together, or none.
    */
  def transactAs[A](user: Subject)(work: DbTx ?=> A): UIO[A] =
    claiming(claim => postgresDatabase.transactOrDie { beginWrite(user); claim(work) })

  /**
    * A transaction that is undone when the work answers an error.
    */
  def transactOrRollbackAs[E, A](user: Subject)(work: DbTx ?=> Either[E, A]): IO[E, A] =
    claiming(claim => postgresDatabase.transactOrRollback { beginWrite(user); work.map(claim(_)) })

  /**
    * Read-only transactions remain available while the user's data is being removed.
    */
  def readAs[A](user: Subject)(work: DbTx ?=> A): UIO[A] =
    postgresDatabase.transactOrDie {
      val _ = sql"""SELECT set_config('app.user_id', $user, true),
                           set_config('transaction_read_only', 'on', true)"""
        .query[(String, String)]
        .run()
      work
    }

  private[repository] def requestDeletion[E, A](
      user: Subject
  )(work: DbTx ?=> Either[E, A]): IO[E, A] =
    postgresDatabase.transactOrRollback {
      beginWrite(user, deleting = true)
      work
    }

  // Only cleanup and settlement of existing retry keys may change rows during deletion.
  private[repository] def maintainAs[A](user: Subject)(work: DbTx ?=> A): UIO[A] =
    postgresDatabase.transactOrDie { setUser(user); work }

  // Quotes, classifications and price sources are stored together for shared and personal assets.
  private[repository] def transactForAsset[A](owner: Option[Subject])(work: DbTx ?=> A): UIO[A] =
    owner.fold(transactWithoutUser(work))(user => transactAs(user)(work))

  // For the tables that belong to nobody, such as prices and the books of the company, and for the jobs that work for
  // all users, whose database users may see every row. For the API a table of users fails here (TN001)

  /**
    * One statement.
    */
  def connectWithoutUser[A](work: DbCon ?=> A): UIO[A] =
    currentRequest.get.flatMap {
      case None    => postgresDatabase.connectOrDie(work)
      case Some(_) => transactWithoutUser(work)
    }

  def transactWithoutUser[A](work: DbTx ?=> A): UIO[A] =
    claiming(claim => postgresDatabase.transactOrDie(claim(work)))

  def transactOrRollbackWithoutUser[E, A](work: DbTx ?=> Either[E, A]): IO[E, A] =
    claiming(claim => postgresDatabase.transactOrRollback(work.map(claim(_))))

  /**
    * For cleaning up after all users. Only the tables with a policy for it show their rows, and
    * only those that can go (`is_cleanup()` in the migrations).
    */
  def transactForCleanup[A](work: DbTx ?=> A): UIO[A] =
    postgresDatabase.transactOrDie {
      val _ = sql"SELECT set_config('app.cleanup', 'on', true)".query[String].run()
      work
    }

  /**
    * The first transaction of `work` that changes something also stores the key of its request, so
    * that either both are there or neither.
    */
  def withKey[R, E, A](keyedRequest: KeyedRequest)(work: ZIO[R, E, A]): ZIO[R, E, A] =
    currentRequest.locally(Some(keyedRequest))(work)

  private def claiming[E, A](transact: Claim => IO[E, A]): IO[E, A] =
    currentRequest.get.flatMap {
      case None               => transact(NoClaim)
      case Some(keyedRequest) =>
        keyedRequest.isClaimed.get.flatMap {
          case true  => transact(NoClaim)
          case false =>
            val claim = ClaimKey(keyedRequest)
            transact(claim) <* keyedRequest.isClaimed.set(true).when(claim.isDone)
        }
    }

}

object UserDatabase {

  case object BeingDeleted
      extends RuntimeException("Personal data is being deleted")
      with scala.util.control.NoStackTrace

  private def beginWrite(user: Subject, deleting: Boolean = false)(using DbTx): Unit =
    if (
      !sql"SELECT public.begin_personal_write($user, $deleting)".query[Boolean].run().contains(true)
    )
      throw BeingDeleted

  /**
    * Another request with the same key was first. Undoes the transaction.
    */
  case object KeyAlreadyUsed
      extends RuntimeException("Another request with this key was first")
      with scala.util.control.NoStackTrace

  /**
    * What happens at the end of a transaction. A trait, because the two cases have logic of their
    * own.
    */
  private sealed trait Claim { def apply[A](result: A)(using DbTx): A }

  private object NoClaim extends Claim { def apply[A](result: A)(using DbTx): A = result }

  private final class ClaimKey(keyedRequest: KeyedRequest) extends Claim {

    // Written by the thread of the transaction, and read after it
    @volatile private var done = false

    def isDone: Boolean = done

    def apply[A](result: A)(using DbTx): A = {
      // Only a transaction that changes something gets a number
      val hasChanges =
        sql"SELECT pg_current_xact_id_if_assigned() IS NOT NULL".query[Boolean].run().contains(true)
      if (hasChanges) {
        setUser(keyedRequest.user)
        // Waits while another transaction with the same key is open
        val added =
          sql"""INSERT INTO request_keys (user_id, request_key, request_hash, created_at, accounting)
                VALUES (${keyedRequest.user}, ${keyedRequest.key: String}, ${keyedRequest.hash}, ${keyedRequest.startedAt}, ${keyedRequest.accounting})
                ON CONFLICT DO NOTHING""".update.run()
        if (added != 1) throw KeyAlreadyUsed
        done = true
      }
      result
    }

  }

  /**
    * Only until the transaction ends, so that a connection never keeps a user. The jobs set none,
    * and need none.
    */
  private def setUser(user: Subject)(using DbTx): Unit = {
    val _ = sql"SELECT set_config('app.user_id', $user, true)".query[String].run()
  }

  /**
    * Does a part of a transaction for another user, such as a message for somebody that `user`
    * invites.
    */
  private[repository] def onBehalfOf[A](user: Subject, recipient: Subject)(work: => A)(using
      DbTx
  ): A = {
    setUser(recipient)
    val result = work
    setUser(user)
    result
  }

  /**
    * Fails when PostgreSQL would show this user of the database every row: because it owns the
    * tables, is a superuser, or may skip the policies.
    */
  def requirePolicies(postgresDatabase: PostgresDatabase): Task[Unit] =
    ZIO
      .fail(
        IllegalStateException(
          "The user of the database skips the policies that keep users apart. Use one that owns no table"
        )
      )
      .unlessZIO(
        postgresDatabase.connect(
          sql"SELECT row_security_active('budget.transactions')".query[Boolean].run().contains(true)
        )
      )
      .unit

  def make(postgresDatabase: PostgresDatabase): URIO[Scope, UserDatabase] =
    FiberRef
      .make(Option.empty[KeyedRequest])
      .map(new UserDatabase(postgresDatabase, _))

  val layer: URLayer[PostgresDatabase, UserDatabase] =
    ZLayer.scoped(ZIO.serviceWithZIO[PostgresDatabase](make))

}

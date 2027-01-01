package moneystack.repository

import java.time.Instant

import zio.*

import com.augustnagro.magnum.*
import moneystack.model.RequestKey
import moneystack.repository.codecs.given
import resourceserver.model.jose.Subject

/**
  * The keys of requests, and how the requests were answered. [[UserDatabase.withKey]] adds them.
  */
final class RequestKeyRepository(database: UserDatabase) {

  def find(user: Subject, requestKey: RequestKey): UIO[Option[StoredRequest]] =
    database.readAs(user)(
      sql"""SELECT request_hash, status::int4, answer FROM request_keys
            WHERE user_id = $user AND request_key = ${requestKey: String}"""
        .query[(Array[Byte], Option[Int], Option[Array[Byte]])]
        .run()
        .headOption
        .map(StoredRequest(_, _, _))
    )

  def saveAnswer(
      user: Subject,
      requestKey: RequestKey,
      status: Int,
      answer: Option[Array[Byte]]
  ): UIO[Unit] =
    database
      .maintainAs(user)(
        sql"""UPDATE request_keys SET status = $status, answer = $answer
              WHERE user_id = $user AND request_key = ${requestKey: String}""".update.run()
      )
      .unit

  /**
    * After a request that was refused although a part of it was done, so that it can be sent again.
    */
  def release(user: Subject, requestKey: RequestKey): UIO[Unit] =
    database
      .maintainAs(user)(
        sql"DELETE FROM request_keys WHERE user_id = $user AND request_key = ${requestKey: String} AND status IS NULL".update
          .run()
      )
      .unit

  /**
    * Removes at most `limit` keys of all users.
    *
    * @return
    *   how many
    */
  def removeBefore(before: Instant, limit: Int): UIO[Int] =
    database.transactForCleanup(
      sql"""DELETE FROM request_keys WHERE ctid = ANY(ARRAY(
              SELECT ctid FROM request_keys WHERE created_at < $before ORDER BY created_at LIMIT $limit))""".update
        .run()
    )

}

object RequestKeyRepository {
  val layer: URLayer[UserDatabase, RequestKeyRepository] = ZLayer.derive[RequestKeyRepository]
}

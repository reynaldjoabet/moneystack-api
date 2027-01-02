# How access token claims reach `withUser`

**ZIO HTTP supplies the claims when it runs the protected handler.** The
authentication middleware returns a value, `verified.claims`. ZIO HTTP adds
that value to the environment of the handler's effect. MoneyStack reads it
by type with `ZIO.serviceWithZIO[AccessTokenClaims]`.

Consider a request to create a budget account. Ben's token identifies him
as `ben`, but the query string and JSON body both say `ownerId=anna`.
Which value reaches the database?

| Step | Value for this request |
| --- | --- |
| Token verification succeeds | `verified.claims.sub` is `ben` |
| The authentication aspect returns its context | `ctx` is Ben's complete `AccessTokenClaims` |
| ZIO HTTP runs the route | The environment contains Ben's claims under the type `AccessTokenClaims` |
| `withUser` invokes the route callback | `user` is the subject `ben` |
| The account is inserted | `budget.accounts.owner_id` is `ben` |

## Follow one request

```text
POST /budget/accounts?ownerId=anna
    │
    ▼
AuthMiddleware.verify ── refused ──► HTTP error, route skipped
    │
    │ verified.claims
    ▼
HandlerAspect.applyHandlerContext
    │
    │ (ctx, request)
    ▼
Handler.@@
    │
    │ provideSomeEnvironment(_.add[AccessTokenClaims](ctx))
    ▼
┌────────── Environment for this request ─────────┐
│ AccessTokenClaims → Ben's claims, sub = "ben"   │
└────────────────────────┬────────────────────────┘
                         │
                         ▼
            HandlerSupport.withUser
            ZIO.serviceWithZIO[AccessTokenClaims]
                         │
                         │ work(claims.sub)
                         ▼
            withJsonBody decodes the account
                         │
                         ▼
            money.createBudgetAccount(user, account)
                         │
                         ▼
            budget.accounts.owner_id = "ben"
```

## Try the same handoff without HTTP

Start with a function that already has verified claims. This example
isolates the environment lookup so you can see both ends in one place.

```scala
import zio.*
import resourceserver.model.jose.Subject
import resourceserver.model.token.AccessTokenClaims

val getUser: ZIO[AccessTokenClaims, Nothing, Subject] =
  ZIO.serviceWith[AccessTokenClaims](_.sub)

def subjectOf(claims: AccessTokenClaims): UIO[Subject] =
  getUser.provideEnvironment(ZEnvironment(claims))
```

Read `ZIO[R, E, A]` as the environment required, the typed failure and the
successful result. Compare the two effects above.

| Effect | Requires | Typed failure | Success |
| --- | --- | --- | --- |
| `getUser` | `AccessTokenClaims` | `Nothing` | `Subject` |
| `subjectOf(claims)` | `Any` | `Nothing` | `Subject` |
| `withUser(work)` | `AccessTokenClaims` | `Response` | `Response` |

`UIO[Subject]` expands to `ZIO[Any, Nothing, Subject]`. The caller has
already supplied the claims, so there is no remaining service requirement.
Supplying a value does no token verification. That is why the production
path starts with the verifier.

The example uses `provideEnvironment` to supply the whole environment.
ZIO HTTP uses `provideSomeEnvironment` to keep the existing scope and
add the claims. The following steps show where that happens.

## 1. Route assembly declares who supplies the claims

In [FeatureRoutes.scala](../src/main/scala/moneystack/http/routes/FeatureRoutes.scala),
`protectedBy` wraps the budget routes with `budgetAccess`. That method accepts
`Routes[AccessTokenClaims, Response]` and calls `auth.protect` with the budget
read and write scopes.

At this point the server is assembling routes. There is no specific user yet.
The first type argument says what the routes will need when a request arrives.

In `zio-http-resource-server` 0.1.0, `AuthMiddleware.protectWith` applies
`@@ authenticate(requirement, name)` to each wrapped route.
The aspect has type `HandlerAspect[Any, AccessTokenClaims]`. Its second
type argument identifies what it will supply to the handler.

## 2. Verification produces the context for one request

In `resourceserver/http/middleware/AuthMiddleware.scala`, the incoming
part of `authenticate` runs the following code for each request.

```scala
verify(request, requirement).foldZIO(
  refused => refuse(request, route, refused),
  verified => ZIO.succeed((verified.nextNonce, (request, verified.claims)))
)
```

A refusal ends the request before the business handler runs. On success,
the tuple contains two separate pieces of information. The outgoing middleware
uses `verified.nextNonce` when preparing the response. The incoming request
and `verified.claims` go to the protected handler.

## 3. ZIO HTTP supplies the environment

These are the steps in ZIO HTTP 3.12.1. The links point to the library source.

1. [Routes.@@](https://github.com/zio/zio-http/blob/v3.12.1/zio-http/shared/src/main/scala/zio/http/Routes.scala#L94-L97)
   applies the aspect to each handler with `self.transform(_ @@ aspect)`.
2. [HandlerAspect.applyHandlerContext](https://github.com/zio/zio-http/blob/v3.12.1/zio-http/shared/src/main/scala/zio/http/HandlerAspect.scala#L125-L138)
   unpacks `(state, (request, ctxOut))` and calls the wrapped handler with
   `(ctxOut, request)`. Here `ctxOut` is the verified claims value.
3. [Handler.@@](https://github.com/zio/zio-http/blob/v3.12.1/zio-http/shared/src/main/scala/zio/http/Handler.scala#L87-L104)
   calls the original handler with the request to obtain a ZIO effect.
   It then supplies the context to that effect on line 100.

```scala
handler.provideSomeEnvironment[Scope & Env0](_.add[Ctx](ctx))
```

**This line connects the middleware to the lookup in MoneyStack.**
Here `handler` is a local variable holding the effect, `Ctx` is
`AccessTokenClaims`, and `ctx` is `verified.claims`. Expanding the shorthand,
the environment transformation for Ben's request is equivalent to:

```scala
environment => environment.add[AccessTokenClaims](verified.claims)
```

The timing matters. Calling the route builds an effect that describes a
lookup. The lookup happens when ZIO runs the effect with the enriched
environment. Another request can run the same route with a different
environment. Neither request has to change a shared current-user variable.

## 4. MoneyStack reads the claims and passes the subject explicitly

[HandlerSupport.withUser](../src/main/scala/moneystack/http/routes/HandlerSupport.scala)
declares the dependency in its return type and reads it inside the effect.

```scala
def withUser(
    work: Subject => IO[Response, Response]
): ZIO[AccessTokenClaims, Response, Response] =
  ZIO.serviceWithZIO[AccessTokenClaims](claims =>
    handleOverflow(handleConflict(handleTimeout(work(claims.sub))))
  )
```

Here is the same method with the environment lookup written out.

```scala
def withUser(
    work: Subject => IO[Response, Response]
): ZIO[AccessTokenClaims, Response, Response] =
  for {
    environment <- ZIO.environment[AccessTokenClaims]
    claims       = environment.get[AccessTokenClaims]
    response    <- handleOverflow(handleConflict(handleTimeout(work(claims.sub))))
  } yield response
```

The lookup uses the same type that ZIO HTTP used in `add[Ctx]`.
The earlier `serviceWith` example extracts a plain `Subject`.
`serviceWithZIO` also runs the effect returned by its callback. Here that
effect can produce an HTTP response on either the success or failure channel.

The callback receives just `claims.sub`. From here on, ordinary Scala
arguments carry the identity. For example, `withJsonBody` passes
`work(user, body)` to the callback in
[BudgetAccountRoutes.scala](../src/main/scala/moneystack/http/routes/budget/BudgetAccountRoutes.scala).

```scala
(user, createBudgetAccountRequest) =>
  money.createBudgetAccount(user, createBudgetAccountRequest.toNewBudgetAccount)
```

[MoneyService.createBudgetAccount](../src/main/scala/moneystack/service/budget/MoneyService.scala)
takes `owner: Subject` separately from the account data. The first argument
comes from the token. The second comes from the JSON. For operations on
existing accounts, the service still needs to check ownership.

## What happens when two requests overlap?

Anna and Ben can call the same route at the same time. Each execution
starts with its own verification result.

```text
       Anna's request                       Ben's request
             │                                    │
             ▼                                    ▼
      Verify Anna's token                  Verify Ben's token
             │                                    │
             ▼                                    ▼
   ┌────────────────────┐                ┌────────────────────┐
   │ Environment A      │                │ Environment B      │
   │ claims.sub = anna  │                │ claims.sub = ben   │
   └─────────┬──────────┘                └─────────┬──────────┘
             │                                    │
             ▼                                    ▼
         withUser                             withUser
             │                                    │
             ▼                                    ▼
    work(Subject("anna"))                work(Subject("ben"))
```

Both lookups use the same type key, `AccessTokenClaims`. The key selects
a value **within the environment of the running effect**. Adding Ben's
claims produces an enriched environment for his handler and leaves Anna's
environment unchanged. The shared `HandlerSupport` instance never stores
either user's identity.

## Verify the result

Run the two suites from the repository root with the integration test
database prerequisites available.

```sh
sbt 'testOnly moneystack.http.FeatureRoutesSpec moneystack.http.routes.HandlerSupportSpec'
```

* [FeatureRoutesSpec](../src/test/scala/moneystack/http/FeatureRoutesSpec.scala)
  exercises the complete HTTP path. Find the test named
  **an owner in the body or the address is ignored: the owner is the user of the token**.
  It sends Ben's request with both `ownerId` and `owner_id` set to `anna`
  in the URL and body. It queries `SELECT owner_id FROM budget.accounts`
  and asserts `owners == List("ben")`. The suite also checks refusal without a token.
* [HandlerSupportSpec](../src/test/scala/moneystack/http/routes/HandlerSupportSpec.scala)
  shows how a test can supply the dependency directly with
  `.provideEnvironment(ZEnvironment(claims))`. It exercises error handling
  without middleware. The integration test above establishes which owner
  actually reaches the database.

To inspect the middleware version declared in [build.sbt](../build.sbt)
after publishing the resource server locally, open the source JAR.

```sh
unzip -p ~/.ivy2/local/moneystack/zio-http-resource-server_3/0.1.0/srcs/zio-http-resource-server_3-sources.jar \
  resourceserver/http/middleware/AuthMiddleware.scala | sed -n '122,136p;190,209p'
```

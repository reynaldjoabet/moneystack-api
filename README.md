# moneystack-api

An API on zio-http for investments, budgets and the books of a company. It only accepts access tokens bound to the sender's key with DPoP. It follows
the rules for resource servers of the
[FAPI 2.0 Security Profile](https://openid.net/specs/fapi-security-profile-2_0-final.html).

## What a request has to pass

1. One `Authorization: DPoP` header. A bearer token is refused, and a token in the URL is ignored.
2. A valid access token (RFC 9068): type, algorithm, signature, issuer, audience and time.
3. One DPoP proof (RFC 9449) by the key the token is bound to, for this method, address and token.
4. A nonce of this server in the proof. A client without one gets it with the first refusal.
5. The authorization server says that the token was not revoked (RFC 7662).
6. The proof was not used before, on any server.
7. The token has the scope of the route.

A token with `authorization_details` or `act` is refused, also when only the answer of the introspection has
them. They can allow less than the scope, or name somebody who acts for the user, and no route here can check that.

If the keys, the authorization server or the database cannot be reached, requests are refused with 503.

## What the API offers

| Address | What it is for | Scopes | Whose data |
|---|---|---|---|
| `/notifications` | What the user should know, and where to send it | `notifications:read`, `notifications:write` | The user's |
| `/me` | Who the token is for | `profile:read` | The user's |
| `/me/data` | [Deletes everything a user has stored](#deleting-the-data-of-a-user) | `user-data:delete` | The user's |
| `/portfolio/...` | Accounts, trades, holdings, performance, goals, loans, net worth | `portfolio:read`, `portfolio:write` | The user's |
| `/budget/...` | Accounts, transactions, budgets, recurring transactions, insights | `budget:read`, `budget:write` | The user's, and accounts of others that they accepted, to read |
| `/accountant/...` | Ledger, invoices, bills, bank rules, stock, reports | `accounting:read`, `accounting:write` | The company's, for its accountants |

- `GET` needs the `read` scope and every other method the `write` scope.
- Exchange rates, and shared assets with their prices and classifications, are the same for all users.
  Changing them needs `market-data:write`, so give that scope only to the program that loads them. It
  is for `POST` on `/portfolio/shared-assets`, and for `PUT` on `/portfolio/quotes`, `/portfolio/fx-rates`, `/portfolio/assets/{id}/classifications/{taxonomy}` and
  `/budget/fx-rates`.
- A job can load the euro's rates of the European Central Bank every day instead, about 30 currencies: see
  [Exchange rates](#exchange-rates). A pair without a rate of its own is converted through the euro.
- The prices of an asset are loaded every day once it has a source: `PUT /portfolio/own-assets/{id}/price-source` with
  `{"provider": "yahoo", "symbol": "AAPL"}` for one's own, or `PUT /portfolio/assets/{id}/price-source` with
  `market-data:write` for a shared one. The other provider is `coingecko`, with its id of the coin, such as `bitcoin`.
  - `since` is the first day to load, at most 5 years back. Without it, it is a year ago.
  - `GET /portfolio/assets/{id}/price-source` says until when prices were loaded, and the `problem` of the last try:
    `unknown_symbol`, `other_currency` (nothing is converted, so the asset must have the currency of the provider) or
    `no_answer`.
  - One user can have the prices of 50 assets loaded. See [Prices](#prices) for the job that does it.
- `/notifications` tells users of payments that are due soon (`remindDaysBefore` of the recurring transaction), of
  invitations, of shared accounts that were deleted, and of prices that were reached (`POST /portfolio/price-alerts` with `assetId`, `direction` `above` or
  `below`, and `price`; at most 100).
  - `GET /notifications` answers the newest 50. They can be read (`POST /notifications/{id}/read`, or `/notifications/read`
    for all) or removed, and are deleted after 90 days.
  - `PUT /notifications/preferences` with `kind`, `inApp`, `email` and `webPush` says how a user wants to hear of one kind.
    At first everything is on.
  - Emails go to the address of `PUT /notifications/email` once the user has sent back the code that arrives there, to
    `POST /notifications/email/verification`. One code a minute and 5 a day.
  - For push messages, the page subscribes in the browser with the key of `GET /notifications/push-key`, and sends the
    `PushSubscription` to `POST /notifications/push-subscriptions`. The message is JSON with `id`, `kind`, `title`, `body`
    and `subjectId`. One user can have 10 browsers.
  - All but invitations and deleted accounts need the worker, and emails and push messages too: see [Notifications](#notifications).
- The scope is not enough for the books: the `sub` of the user must also be in `accounting.accountant`.
  The server can only read that table, so an administrator adds people, and everyone else gets 403:

  ```sql
  INSERT INTO accounting.accountant (subject) VALUES ('<sub of the user>');
  ```
- Nothing that was posted to the ledger can be changed or deleted, also not by the server's database
  user. The database also refuses lines that are added to an entry later, and entries that don't
  balance. A mistake is corrected with a reversal.
- A request that makes something can be sent again without making it twice, with an `Idempotency-Key`: see
  [Sending a request again](#sending-a-request-again).
- A body has at most 64 KB, also a CSV file, except an [attachment](#attachments). Numbers must be below 100,000,000,000,000 and dates from
  1900 to 2200 (`InputLimits`). JSON has at most 32 levels (`JsonReader.readTree`).
- Sharing an account only invites the other user. Nothing changes for them before they accept:

  | Request | Who | What it does |
  |---|---|---|
  | `POST /budget/accounts/{id}/shares` | The owner | Invites a user |
  | `GET /budget/invitations` | The other user | Lists the invitations |
  | `POST /budget/invitations/{id}/accept` | The other user | Accepts the account with this id |
  | `DELETE /budget/accounts/{id}/shares/{user}` | Either of them | Takes back, declines or ends it |

  An account has at most 20 members and open invitations, and one user can have at most 5 open
  invitations to the same other user. One user can accept at most 50 accounts of others. One more gets
  409.
- Members see a transfer between a shared account and one that they can't see with its title, amount
  and date. Its note, tags and other links are left out.
- One user can keep 6 requests running on each server (`MAX_REQUESTS_PER_USER`). One more gets 503
  with `Retry-After`.
- All users together can keep 8 requests running on each server that load much of a user's data
  (`MAX_HEAVY_REQUESTS`): the portfolio reports, changes and imports of activities, and the import,
  export, both kinds of suggestions (transfers and recurring transactions) and rule runs of the budget. One more gets the same 503.
- `GET /portfolio/activities` answers the newest 100, or up to 500 with `limit`, like
  `GET /budget/transactions`. For older ones, ask again with an earlier `to`.
- An answer over 64 KB is sent in pieces, and until the client has taken it, it counts as one of the
  user's requests. All of them together take at most 64 MB (`MAX_UNSENT_BYTES`), and one more gets
  503. One that takes longer than 135 seconds to send is cut off: 5 more than the longest time limit of a
  route. A client that reads slowly keeps its share of the 64 MB for that long.
- `GET /budget/export` also has what others share with the user, and holds at most 25,000 transactions
  (`MaxExport`). A split counts as one more, and so do each 1000 bytes of notes and each 10 tags.
  Above that it answers 400, so ask for a shorter period.
- A transaction, split, category or rule has at most 50 tags, and a transaction at most 200 splits.
  Tags that a category or a rule adds are left out when there is no room. A search (`q`) has at most
  100 characters.
- A position can be split at most 100 times while it is open.
- Once a user has stored as much as `MAX_STORED_PER_USER` allows, everything but `GET` and `DELETE`
  gets 409 in the portfolio and the budget. Deleted transactions count until the trash is emptied.
- `POST /budget/recurring-transactions/process` records at most 100 payments, so call it again until `recorded` is
  0. `asOf` can be at most a year ahead.
- `/portfolio/ventures` keeps private investments without a market price, such as a share in a fund or a startup, and
  `/portfolio/venture-platforms` whom they were made through. A new deal starts with the fees of its platform.
  - A deal starts with its principal and entry fee. What happens later goes to `POST /portfolio/ventures/{id}/events`,
    with `kind` and `date`:

    | `kind` | What it is | Also needs |
    |---|---|---|
    | `capital_call`, `fee` | Money that was paid in | `amount` |
    | `capital_refund` | Money that came back because it was not needed | `amount` |
    | `distribution` | Money that was paid out | `amount`, before the manager's part |
    | `exit` | A sale, of everything if `valueAfter` is 0 | `amount`, `valueAfter` |
    | `valuation`, `writedown` | What it is worth now. Written off if 0 | `valueAfter` |

  - The manager's part (`carry`) of a payout is worked out: `carryBps` of the profit, once everything that was paid in
    has come back, and with it `hurdleBps` a year on what had not come back yet. `manualCarry` replaces it, for a
    statement that says something else.
  - Before the first valuation a deal is worth what it cost. After one, later calls, refunds and payouts change the value.
  - Events can't be changed, only deleted and added again. One that makes the others impossible, such as a refund of
    more than was paid in, gets 409.
  - Deals count in the net worth. `exclude=venture` leaves them out.
  - They are not connected to the transactions of the budget: exclude the payment there from the statistics, or it counts
    as spending.
- `GET /portfolio/liabilities/upcoming` answers the loan payments of the next 30 days, or up to 366
  with `days`. A recorded payment settles the due date it is nearest to.
- `loans=true` on `GET /budget/calendar` and `GET /budget/subscriptions/cost` adds those payments. The
  token needs `portfolio:read` too, or the answer is 403. In the calendar they lower the balance of all
  accounts together, and cause no warning about one account, because a loan doesn't say which account pays
  it. Leave them out if the loan is also a recurring transaction in the budget, or it counts twice.
- `GET /budget/transactions/{id}/refund-suggestions` answers, for income, the purchases of the six
  months before it that it may give back, and for an expense the income of the six months after it. The
  same amount comes first, then the same payee, then the closest day.
- Two categories, payees, tags or accounts become one with `POST /budget/{categories|payees|tags|accounts}/{id}/merge`
  and `{"into": "<the other id>"}`. Everything that refers to the one in the address then refers to the other one. It
  can't be undone.
  - Limits of categories and balances of accounts are added up. A budget that counted or left out one of the two counts
    or leaves out all of the merged one; if it did both, it counts it.
  - Transfers between two merged accounts are deleted, so that needs `"deleteTransfersBetween": true`. Without it the
    answer is 409. The balance stays the same.
  - People who share the account that stays see the transactions of the other one too. Those who shared only the other
    one see nothing any more.
  - At most 20 accounts can become part of one.
- `POST /budget/accounts/{id}/import` reads `?format=csv` (the default), `ofx` (also QFX) and `qif`. OFX uses the bank's
  own ids, so equal purchases on one day stay apart. When the dates of a QIF file can be read in two ways, it asks for
  `dateOrder=dmy` or `dateOrder=mdy`. The same purchase from a CSV file and from an OFX file is recorded twice.
- `POST /budget/transactions/{id}/attachments?name=receipt.pdf` adds a file to a transaction: JPEG, PNG, WebP or PDF, at
  most 10 MB. The body is the file itself. A transaction can have 10 files, and a user 1 GB.
  - `GET /budget/attachments?transaction={id}` lists them, for up to 500 transactions (repeat `transaction`).
    `GET /budget/attachments/{id}` answers the file, always as a download, and `DELETE` removes it.
  - Whoever sees the transaction sees its files, only its owner changes them. A transaction in the trash keeps them.
  - One user can send or load 2 files at once, and all users together 8 on each server.
  - Without a place for files the answer is 409: see [Attachments](#attachments).
- `/budget/bank-connections` loads transactions from banks twice a day, through a provider where the user has an account:

  | `provider` | Banks | What the user enters |
  |---|---|---|
  | `simplefin` | USA, Canada | `token`: a setup token of the SimpleFIN Bridge. It works once |
  | `lunch_flow` | Many countries | `token`: an API key |
  | `monobank` | Monobank, Ukraine | `token`: a personal token of api.monobank.ua |
  | `akahu` | New Zealand | `token`: the user token, and `appToken`: that of the personal app |

  - `POST` and `PUT .../{id}/tokens` store the token and answer 202. A worker shows it to the provider a few seconds
    later. Until then `status` in `GET /budget/bank-connections` is `connecting`, and then `loading_accounts`. When it is
    `ready`, the bank accounts are there, or `problem` says why not. The worker tries a provider that doesn't answer again
    for about 10 hours.
  - `PUT .../{id}/accounts/{accountId}` with `budgetAccountId` and `since`
    says where the transactions of one go: 180 days back without `since`, at most 2 years. The currencies have to be the
    same. `"budgetAccountId": null` stops it.
  - What was loaded waits for review, and is one import in `GET /budget/imports`, which can be undone. A transaction that
    the user deletes doesn't come back.
  - A purchase that is there already, from a file or typed in, is recorded a second time. Choose `since` after it.
  - `POST .../{id}/sync` loads now, at most once an hour, and `POST .../{id}/refresh` (202) asks for accounts
    and balances.
  - `problem` says why something is missing: `tokens_refused` (send new ones to `PUT .../{id}/tokens`),
    `bank_login_needed` (at the provider), `storage_full` or `unavailable` (it is tried again). The user is told of the
    first three.
  - A user can have 10 connections. Without a key for the tokens the answer is 409: see
    [Bank connections](#bank-connections).
- `/budget/templates` keeps up to 200 transactions to start new ones from. `POST /budget/templates/{id}/use` records one;
  `date`, `amountMinor` and `toAmountMinor` in the body are for what is different this time.
- `GET /budget/insights/pivot?lines=category&columns=month` answers a table of spending, or of income with `kind=income`.
  Lines and columns can be `category`, `parent_category`, `payee`, `tag`, `account` or `month`. What has two tags is in
  the lines of both, but only once in the total.
- `GET /budget/recurring-transactions/suggestions` answers payments and income that came back at least 3 times in the
  last 25 months, on steady days and for about the same amount, and that are no recurring transaction yet. One
  payment in between that was missed or made twice doesn't matter, nor do dates and long numbers in the title. Two
  plans of one payee are two suggestions if their amounts differ.
- To accept a suggestion, send its `transactionIds` as `pastTransactionIds` to `POST /budget/recurring-transactions`:
  they become payments of it. At most 120, on different days before `startDate`.
- To reject one, send its `budgetAccountId`, `txKind`, `payeeId`, `title` and `amountMinor` to
  `POST /budget/recurring-transactions/rejected`. It isn't suggested again unless its amount changes by more than about
  a quarter. `GET` on the same address lists the newest 500, and `DELETE` with the id lets it be suggested again.
- In an exported CSV file, a text that a spreadsheet would take for a formula has a `'` in front. The
  import removes it.
- An asset that a user adds (`POST /portfolio/assets`, or an unknown symbol in an import) is only
  theirs: nobody else sees it, and somebody else can use the same symbol. They set its prices and
  classifications themselves, with `PUT` on `/portfolio/own-assets/{id}/quotes` and
  `/portfolio/own-assets/{id}/classifications/{taxonomy}`. One user can have 500 of them.
- A user can't add a symbol that is shared already. When it becomes shared later, they keep their own,
  and its symbol goes on meaning theirs. `shared` in `GET /portfolio/assets` says which one it is.
- `GET /portfolio/assets` answers the first 100 by symbol, or up to 500 with `limit`. For the next ones,
  ask again with the last symbol as `after`.
- With `PROOF_STORE=memory` there is no database, so only `/me` is there.

### Sending a request again

When an answer gets lost on the way, a client can't know whether its payment was recorded. With an
`Idempotency-Key` it can send the request again, and the server does the work only once:

```
POST /budget/transactions
Idempotency-Key: "8e03978e-40d5-43e8-bc93-6894a57f9324"
```

The client makes a new key for each thing that it wants to do, and uses the same one each time it sends that again.
Only the key and the request stay the same: each try needs a new DPoP proof.

| The client sends | Answer |
|---|---|
| The same key and the same request | The first answer again, and nothing is done |
| The same key with another request | 422 |
| The same key while the first request is still being worked on | 409. Try again a little later |
| The same key after the server stopped in the middle, or after an answer over 64 KB | 409. Look up whether the work was done |
| The same key after the request was refused | It is worked on as if it were new, because nothing was done the first time |
| A key without quotes, over 255 characters, or with other characters than printable ASCII | 400 |

- It works for each `POST` of the features, except uploads of files, which answer 400. The key is optional.
- `GET`, `PUT` and `DELETE` ignore it: sending those twice changes nothing more.
- A key is kept for 24 hours. Two users can use the same one. Accounting retries require current accountant
  membership, including when the server already has an answer.
- The header follows a [draft of the IETF](https://datatracker.ietf.org/doc/draft-ietf-httpapi-idempotency-key-header/)
  (version 09), which is not finished. The limits of 24 hours, 255 characters and 64 KB are our own.

### Deleting the data of a user

`DELETE /me/data` deletes what the user has in the portfolio, the budget and the notifications, files included.

- It answers 202, and the work starts two minutes later, in the background. `GET /me/data/deletion` answers 200 while it
  goes on, and 404 once it is done or when nobody asked for it.
- The user must have logged in less than 5 minutes ago, because this can't be undone. So the token needs the
  claim `auth_time`. Without it, or when it is older, the answer is 401 with `insufficient_user_authentication`
  (RFC 9470), and the app has to let the user log in again.
- While deletion is pending, personal writes return 409. Reads, requests to check progress and repeat deletion
  requests remain available. Accounting and shared market data have their own access rules.
- V47 uses PostgreSQL transaction advisory locks. Writers for the same user can run together. A deletion
  request waits for earlier writers, and subsequent writers check the deletion row after taking the lock
  under READ COMMITTED. The two-minute delay also gives in-flight file uploads time to finish outside PostgreSQL.
- Accounts that the user shared are deleted for the other members too. So the first answer is 409 with the error
  `shared_accounts`, and a list of these accounts and their members in `sharedAccounts`. Show it to the user, and
  send `DELETE /me/data?endSharing=true` if they agree. Invitations that nobody accepted are not in the list.
- Each member gets a notification (`shared_accounts_deleted`), one for all accounts of that user. It has no name of an account or
  a person, because it can also be an email, and the owner could write anything in the name.
- Accounts that others shared with the user stay with their owner, and only the share ends.
- The books of the company stay as they are, with the `sub` of who made an entry. They belong to the
  company, and the law often says how long it must keep them.
- Personal deletion removes personal request keys. Company accounting keys keep their normal expiry so a retry
  cannot post the same entry twice. For keys written before V46, the server discards the answer and keeps the
  key until expiry because the original feature is unknown. Such retries return 409 for a matching request.
- Each worker reserves one deletion for 15 minutes and allows eight minutes for a batch, including at most
  50 files. A worker must still own the reservation to change the schedule or finish the deletion.
- The login itself is at the authorization server, and logs and backups keep what they have until they are deleted
  themselves.
- If the server stops or the storage of the files can't be reached, the work goes on later where it was. See
  `user_deletions_failed_total` in [Metrics](#metrics).

## Adding a route

[How access token claims reach `withUser`](docs/access-token-claims.md) follows a budget account request from token verification to the stored owner.

```scala
val routes: ApiRoutes = authMiddleware.protect(OAuthScope(ScopeToken("accounts:read")))(Routes(
  Method.GET / "accounts" -> handler { (_: Request) =>
    ZIO.serviceWith[AccessTokenClaims](claims => Response.text(claims.sub))
  }
))
```

The server only takes `ApiRoutes`, so a route without `protect` does not compile. For one that needs no
token, write `ApiRoutes.public(Routes(...))` and say why.

`protect` checks who sends the request and the scope. It does not check whose data is asked for: each route
does that itself, see [Whose data is it](#whose-data-is-it).

`BudgetRoutes` is an example. A new feature gets a folder with its name in each package that it needs, such as `http/routes/budget` for its routes, `http/request/budget` and `http/response/budget` for their JSON, `service/budget`, `repository/budget`, `repository/codecs/budget` and
`model/budget`. Its errors go in `model/error`, and what a caller is told about them in `http/error`. Add its routes and scopes in `FeatureRoutes`, its layers in `FeatureLayers`, and the rights
on its tables in `src/main/resources/db/migration/afterMigrate.sql`.

A new table with data of users also needs:

- a policy in its migration, see [What the database checks itself](#what-the-database-checks-itself),
- a row in `RowsOfUser` in the tests. `RowLevelSecuritySpec` fails for a table without a policy,
- a place in the `Parts` of `UserDeletionRepository`, so that it is deleted with the user.

### Whose data is it

A token with `accounts:read` says that the caller may read accounts, not which ones. It is like the key card
of a hotel: it proves that you are a guest, but something still has to check that it opens only your room.

Say that Anna owns account 1 and Ben owns account 2. Anna's token is valid, with `sub` `anna` and the scope
`accounts:read`:

| Anna sends | `protect` | What has to happen |
|---|---|---|
| `GET /accounts/1` | Lets it through | She gets her account |
| `GET /accounts/2` | Lets it through too | 404, because it is Ben's |

She only changed the number in the address. Nothing is stolen or forged, so the checks of the token and the
proof cannot stop her, and the compiler cannot know whose account it is.

`accounts` is only an example here. The real routes, such as those of `/portfolio/accounts`, do it the right way.
Wrong, because it never looks at who is asking:

```scala
accounts.find(accountId) // SELECT id, balance FROM account WHERE id = ?
```

Right, because the user is part of the search:

```scala
ZIO.serviceWithZIO[AccessTokenClaims](claims =>
  accounts.find(accountId, owner = claims.sub) // ... WHERE id = ? AND owner = ?
)
```

The number of the account may come from the address: it only says what she wants. Who she is has to come from
the token. The authorization server signed that, so she cannot change it, but she can type anything in the
address and the body:

```
GET /accounts/2?owner=ben
```

```scala
accounts.find(accountId, owner = ownerFromAddress) // wrong: finds Ben's account, because Anna typed "ben"
accounts.find(accountId, owner = claims.sub)       // right: account 2 is not Anna's, so nothing is found
```

- The same goes for changes: `UPDATE` and `DELETE` need the owner in their `WHERE` too.
- Answer 404 when no row is found, so that nobody learns which accounts exist.
- Test it for each route with an id: Anna asks for Ben's account and gets 404.

#### What you need besides `sub`

`sub` says who is asking, but not which accounts they may use: only your own database knows that. How much it
has to know depends on the case. Start with the first, and add the others only when you need them.

**1. Each account has one owner.** `sub` and an `owner` column are enough, as above:

| id | owner |
|---|---|
| 1 | anna |
| 2 | ben |

**2. Several people use one account.** Anna and Ben share account 3. The `owner` column holds only one name, so
one of them would be refused. The names go in a table of their own, `account_access`, with a row for each
person and what they may do:

| account_id | user_id | can_view | can_pay |
|---|---|---|---|
| 1 | anna | yes | yes |
| 2 | ben | yes | yes |
| 3 | anna | yes | yes |
| 3 | ben | yes | no |

`sub` is still what you search with, but in this table:

```sql
SELECT a.id, a.balance
FROM account a
JOIN account_access x ON x.account_id = a.id
WHERE a.id = ?       -- from the address: what she wants
  AND x.user_id = ?  -- from the token: who she is
  AND x.can_view     -- what she may do with it
```

**3. An app may see only some of a user's accounts.** Anna uses a budgeting app. Its token also has her
`sub`, because it acts for her, and names the app in `client_id`. With only `sub` and the scope, the app could
read all her accounts. If she allowed only account 1, the route has to find that choice in one of these:

| Where | When |
|---|---|
| Your own database: a table with `sub`, `client_id` and the account | Your own system asks her which accounts to share. Works with every authorization server |
| `authorization_details` in the token ([RFC 9396](https://www.rfc-editor.org/rfc/rfc9396), section 9.1) | The authorization server asks her, and supports it |
| `authorization_details` in the answer of the introspection (section 9.2) | The same |

It looks like this. Which fields it has, such as `accounts`, is up to you and your authorization server:

```json
"authorization_details": [{ "type": "account_information", "accounts": ["1"] }]
```

This server refuses such a token, because it would let the app see all accounts otherwise. To use it, change the
[server library](#the-server-library) first, and check both in the route: Anna may use the account, and the app may see it. Keycloak 26.8.2 refuses it, so there
it has to be your own database.

If only your own apps use the API, and may see all that their user can see, you need none of this.

Some other cases:

| Case | What it also needs |
|---|---|
| Several ids in one request: a transfer from account 1 to 2 | A check for each id. Anna must be allowed to pay from account 1, but 2 may be somebody else's |
| Support staff | A scope and routes of their own, and a record of who looked at what |
| A program without a user | `sub` is then the program, so decide what each one may see |

So the whole rule is: take who is asking from the token, and look up in your own database what they may do
with exactly this item. If an app may see less than its user, look that up too.

#### What the database checks itself

Every query has the user in its `WHERE`. If one is ever forgotten, PostgreSQL still shows only the rows of this
user, with row-level security (`V41__row_level_security.sql`).

`UserDatabase` is the only way to the database for the features. It tells PostgreSQL at the start of each transaction who
is asking:

| Method | For |
|---|---|
| `readAs(user)` | Read-only queries. PostgreSQL refuses writes in this transaction |
| `transactAs(user)`, `transactOrRollbackAs(user)` | Personal writes, including bank imports. Take a shared transaction lock and refuse the change if deletion is pending |
| `requestDeletion(user)` | Take the exclusive lock for the same user before checking shared accounts and recording deletion |
| `maintainAs(user)` | Internal cleanup and settlement of existing retry keys |
| `connectWithoutUser`, `transactWithoutUser` | Tables that belong to nobody, such as rates. A table with users then fails with `TN001`. It doesn't answer "nothing found", which would hide the mistake |
| `transactForCleanup` | The few jobs that delete old rows of everybody |

- These tables have no policy, because they don't belong to a user: exchange rates, the prices, classifications and sources of assets,
  the used proofs, and the books. Who may see the books is in `accounting.accountant`. Everybody can read the list of
  assets too, but the repositories show only shared ones and the user's own.
- The policies don't hold for the owner of the tables, who runs the migrations and the triggers. So the server doesn't
  start with a database user that the policies don't hold for.
- The users of the jobs for prices, notifications and banks may see the rows of everybody, but only in the tables
  that `afterMigrate.sql` gives them.
- It costs time. Measured for a user with 50,000 transactions: the newest 50 took as long as before (9 ms), a sum of all
  by account 7 ms instead of 5, and one of all with their splits 40 ms instead of 14.

## Where things are

The server itself is a library, the project `zio-http-resource-server`, with the package `resourceserver`. It
checks access tokens and DPoP proofs, and starts, limits, measures and stops everything: `AuthMiddleware`,
`ApiRoutes`, `ServerConfig`, `PostgresDatabase`, and `ResourceServerApp`, which `Main` extends. Its tests, also
those that attack it, are in that project. See [The server library](#the-server-library).

Our own code has the package `moneystack`. The first folder says what a class does, and the one inside it
what it is about, such as `http/routes/budget`, `service/budget` and `repository/budget`.

| Package | What is in it | Uses |
|---|---|---|
| `moneystack` | `Main`, which starts the server with our API. `Migrations` makes the tables in development. `FeatureLayers` puts the parts of the features together | all |
| `job` | Programs with a process of their own (`JobApp`): `ReferenceRateJob` loads exchange rates, `PriceJob` loads prices, `NotificationWorker` sends notifications and `BankSyncWorker` connects banks and loads their transactions. Long-running workers expose `/metrics` and `/health/live` via `WorkerServer` | `Main`, for the format of the logs, `service`, `repository`, `config`, `client`, `model` |
| `http/routes` | The routes of `portfolio`, `budget`, `accounting`, `notification` and `userdata` (deleting everything), which `FeatureRoutes` protects | `service`, and the rest of `http` |
| `http/middleware` | `UsageLimitMiddleware`: how much one user may ask for and keep. `IdempotencyMiddleware`: answers a repeated request | `repository`, `config` |
| `http/error` | What a caller is told for each error in `model/error`, with its HTTP status | `model` |
| `service` | The rules of the features. `BankTokenCipher` encrypts the tokens of users' banks | `repository`, `client`, `attachments`, `config` |
| `http/request`, `http/response` | What a caller sends and what the routes answer, with their JSON. `RequestDecoder` checks every JSON field and uses jsoniter-scala with a ZIO JSON fallback. `ResponseEncoder` writes UTF-8 bytes directly. A request is turned into a type of `model` by a method of its own | `client/banks`, `model` |
| `repository` | The data of the features, in PostgreSQL. All of it goes through `UserDatabase`, which says whose request it is. How a type is stored is in `repository/codecs`: in the folder of its topic, such as `repository/codecs/budget`, or in the `package.scala` of `codecs` for the types that topics share | `model` |
| `config` | `ReferenceRateConfig`, `PriceConfig` and `NotificationConfig`: the settings of the programs in `job`. `ApplicationConfig`: the settings of the server (`ServerConfig`) and our own (`MoneyConfig`, `UsageConfig`, `MigrationConfig`, `AttachmentConfig` and `BankConfig`), read and checked at startup | `client`, `model` |
| `client` | Calls other systems, each in a folder of its own | `infra` |
| `client/europeancentralbank` | Loads the exchange rates of the European Central Bank | `model` |
| `client/yahoofinance`, `client/coingecko` | Load prices. Both are a `PriceClient` of `client/prices` | `client/prices`, `model` |
| `client/simplefin`, `client/lunchflow`, `client/monobank`, `client/akahu` | Load transactions of banks. All are a `BankClient` of `client/banks` | `client/banks`, `model` |
| `client/s3` | Keeps files in a bucket | `attachments`, `model` |
| `client/resend`, `client/webpush` | Send emails, and encrypted messages to browsers | `model` |
| `attachments` | `AttachmentStorage`, which keeps files, and the one that keeps them in a folder | `model` |
| `infra` | Technical code that is not about a feature. `PublicHttpClient` is the client for addresses that users choose, and only calls `PublicAddresses`. `MicrosecondClock` is not used now | |
| `model` | The values and documents of the features, without any effects. Their errors are in `model/error`, and small types that every feature uses, such as `Title`, in its `package.scala` | |

A package can also use what is below it in the table, but never what is above it.

Every type that others use has a file of its own, named after it. Only ids and other small types with a rule are together, in the
`package.scala` of their topic.

A type in `model` is in the folder of the topic that uses it, such as `model/budget`. What a service takes and returns is
in `model` too, because a service knows nothing about requests and answers. A route answers with what the service
returned. A new setting goes in `ApplicationConfig`, in the class of its topic.

`http/request` has what a caller sends, with names such as `CreateGoalRequest`. The route turns it into what the service
takes: `createGoalRequest.toNewGoal` is a `NewGoal`. So a field can get a new name in `model` without changing the JSON that
callers send. What makes something new is called `New…`, and what both makes and changes it `…Input`.

`http/response` has how the types of `model` are written as JSON. Most are written as they are. A type with fields that
no caller needs, such as the owner of a `Goal`, has a class with the others: `GoalResponse`. The JSON writer of `Goal`
makes it, so a `Goal` inside another answer has the same fields, and a route can't forget it. The types that are only an
answer are there too, such as `PushKeyResponse`.

The names of the fields in the JSON are those in the code. `ResponseFieldsSuite` compares them with
`src/test/resources/response-fields.txt`, so that a field with a new name, or a new field, doesn't reach callers unnoticed.
When such a change is meant, the test says how to accept it. To keep the old JSON, give the answer a class of its own in
`http/response`, like `GoalResponse`.

### The server library

The library is published locally. CI uses the newest `main` of it, so do the same here. In the folder of
`zio-http-resource-server`:

```
RELEASE_VERSION=0.1.0 sbt publishLocal
```

The library brings zio-http and the test kit (`resourceserver.testkit`). Both projects use Scala 3.9 LTS.
MoneyStack also declares ZIO, Streams and the ZIO test modules together in `project/Dependencies.scala`
so they resolve to the same release. Check the [ZIO release notes](https://github.com/zio/zio/releases)
for behavior changes when upgrading. The native crypto jar is selected separately for each platform.

- After a change there, publish it again. The version stays the same, and sbt finds the new code.
- After a change to the libraries it uses, also stop sbt here (`sbt --client shutdown`) and delete `target` and
  `project/target`. sbt remembers the old list of libraries for a version, also after `clean`.
- CI checks out `main` of the library and runs `publishLocal`. Push a change there before the code here that
  needs it. The log of the checkout step shows the commit that was used. The library version must match
  `build.sbt`. Its release version is independent of the API image tag.
- `accp` and `magnum` in `project/Dependencies.scala` must have the same versions as there.
- When it needs a new migration, copy that to `src/main/resources/db/migration`.

## Settings

All of them are environment variables. The server checks them all before it listens, reports every
mistake by name, and stops with status 1.

| Name | Default | Meaning |
|---|---|---|
| `PUBLIC_URL` | | The https address that clients use, without a slash at the end |
| `ISSUER` | | The authorization server, exactly as in the `iss` of its tokens |
| `AUDIENCE` | | The name of this API in the `aud` of the tokens |
| `ACCESS_TOKEN_ALGORITHMS` | `ES256,PS256,Ed25519,EdDSA` | What tokens may be signed with. Set it to `PS256` once the authorization server uses that: NIST has [deprecated](https://csrc.nist.gov/projects/crypto-transitions) ES256 and Ed25519. The server does not start when `JWKS_URI` has no key for it |
| `DPOP_ALGORITHMS` | `ES256,PS256,Ed25519,EdDSA` | The same for DPoP proofs, once every client uses `PS256`. Clients are told which ones |
| `JWKS_URI` | | Its public keys |
| `INTROSPECTION_URI` | | Its introspection endpoint |
| `INTROSPECTION_CACHE_SECONDS` | `10` | How late a revocation can take effect, 0 to 60 |
| `CLIENT_ID` | | The name of this API at the authorization server |
| `CLIENT_PRIVATE_KEY` | | A private JWK: RSA of 2048 to 8192 bits, best with 3072. EC on P-256 and Ed25519 work too, but NIST has deprecated them. Register the public key there, for `private_key_jwt` |
| `DPOP_NONCE_KEY` | | `openssl rand -base64 32`. The same on every server |
| `DPOP_NONCE_PREVIOUS_KEY` | none | A second key that is accepted, for changing the first |
| `DATABASE_HOST`, `_NAME`, `_USER`, `_PASSWORD` | | PostgreSQL, for the used proofs and the features |
| `DATABASE_PORT` | `5432` | |
| `DATABASE_TLS` | `verified` | The API and jobs accept `disabled` only with `ENVIRONMENT=development` |
| `DATABASE_POOL_SIZE` | `8` | Connections of each server. 4 and 16 were not faster, see [How much one server can do](#how-much-one-server-can-do) |
| `DATABASE_OWNER`, `DATABASE_OWNER_PASSWORD` | none | The user that owns the tables. With both, the server runs the migrations when it starts. Only with `ENVIRONMENT=development`: in production the server refuses to start with them |
| `BASE_CURRENCY` | `USD` | What the books are kept in, and what amounts are shown in unless a request names a currency. The server does not start when the books are kept in another one |
| `MARKET_DATA_CLIENT_IDS` | none | The client ids that may change shared prices and rates, with commas between them. Any other client gets 403, also with the scope `market-data:write`. Without it, the scope is enough |
| `VAPID_PUBLIC_KEY` | none | What browsers need to get push messages, the same as in `deploy/notifications`. Without it they can't subscribe |
| `ATTACHMENTS_S3_ENDPOINT`, `_BUCKET`, `_ACCESS_KEY_ID`, `_SECRET_ACCESS_KEY` | none | The bucket for files of transactions. All four, or none. The endpoint is an https address without a slash at the end |
| `ATTACHMENTS_S3_REGION` | `auto` | The region of the bucket. `auto` is what Cloudflare R2 has |
| `ATTACHMENTS_DIR` | none | Instead of a bucket, the whole path of a folder. For development, or for a single server whose disk stays |
| `BANK_TOKENS_KEY` | none | `openssl rand -base64 32`. Encrypts the tokens of users' banks. The same on every server. Without it nobody can connect a bank |
| `BANK_TOKENS_PREVIOUS_KEY` | none | A second key accepted for decryption while rotating `BANK_TOKENS_KEY`. Tokens decrypted with it are lazily re-encrypted under `BANK_TOKENS_KEY` |
| `HOST`, `PORT` | `0.0.0.0`, `8080` | Where the server listens |
| `METRICS_HOST`, `METRICS_PORT` | `127.0.0.1`, `9464` | Kubernetes sets `METRICS_HOST=0.0.0.0` for probes and Prometheus behind NetworkPolicy. The port must differ from `PORT` |
| `MAX_CONCURRENT_REQUESTS_PER_CLIENT` | unset | Concurrent protected handlers per verified OAuth client ID on each API pod |
| `MAX_CONCURRENT_REQUESTS` | `200` | One more gets 503. At 200 the slowest 1% took less than half a second, see [How much one server can do](#how-much-one-server-can-do) |
| `MAX_REQUESTS_PER_USER` | `6` | Requests of one user that each server works on at once. One more gets 503. Keep it below `DATABASE_POOL_SIZE`, or one user can take every connection |
| `MAX_STORED_PER_USER` | `25000` | What one user can store. A transaction is 1, an account 100 (`UsageRepository`). Together with `MAX_HEAVY_REQUESTS` it decides how much memory reports need, see below |
| `MAX_HEAVY_REQUESTS` | `8` | Requests that load much of a user's data (`heavyRoutes`) that each server works on at once, for all users together. One more gets 503. Keep it above `MAX_REQUESTS_PER_USER`, or one user can take every place. See below |
| `MAX_UNSENT_BYTES` | `67108864` | How much of large answers can wait in memory for slow clients, all together. An answer that is larger by itself is never sent |
| `SHUTDOWN_DRAIN_SECONDS` | `5` | How long it still answers after `/health/ready` turns 503 |
| `TRACES_URL` | none | Where traces of requests are sent, such as `http://otel-collector:4318/v1/traces` (OTLP over HTTP). Nothing is traced without it. `deploy/base/networkpolicy.yaml` has to allow the connection |
| `TRACES_SAMPLE_PERCENT` | `5` | How many of 100 requests are traced, 1 to 100. A starting value: how many you need depends on your traffic |
| `TRACES_SERVICE_NAME` | `resource-server` | The name of this API in the traces. Set it to `moneystack-api` |
| `ENVIRONMENT` | `production` | `development` allows `PROOF_STORE=memory` and `DATABASE_OWNER` |
| `PROOF_STORE` | `postgres` | `memory` needs no database, but is only safe with a single server that never restarts |

Reports load what a user has stored into memory, so `MAX_STORED_PER_USER` times `MAX_HEAVY_REQUESTS` has to fit.
Measured in a container with the memory (768 MB) and Java options of the Pod, with 10 users who each sent 6 requests at a
time for reports over 100 years, and whose transactions and activities were each as many as the limit:

| Stored | Heavy requests | Result |
|---|---|---|
| 50,000 | 8 | Ran out of memory once, and once answered nobody |
| 50,000 | 4 | Went on |
| 25,000 | 8 | Went on |
| 50,000 | 8, and no client read its answers | Went on |
| 25,000 | 6, and no client read its answers | Went on |

For more stored data, allow fewer heavy requests or give the Pod more memory.

### How much one server can do

Measured with `bench.LimitsTest`: 500 users who open the ordinary pages and sometimes record a transaction, all at the
same moment. The server had two processors, the memory for Java of the Pod, and asked the authorization server about each request.
A caller sends its next request as soon as it has an answer, or a second after a 503:

| Requests at once | Answered per second | Half took less than | 99% took less than | Refused with 503 |
|---|---|---|---|---|
| 8 | 461 | 16 ms | 72 ms | none |
| 32 | 535 | 41 ms | 117 ms | 2% |
| 100 | 692 | 56 ms | 187 ms | 8% |
| 200 | 697 | 97 ms | 313 ms | 15% |
| 300 | 776 | 129 ms | 444 ms | 18% |

- **`MAX_CONCURRENT_REQUESTS=200` is a good value.** With more callers than that the server still answers as many requests, and
  none gets near its time limit of 10 seconds.
- **`MAX_HEAVY_REQUESTS=8` is reached first**, long before 200: most of the refusals up to 100 come from it. About one in five
  of these requests is a report of the portfolio. It protects the memory, so raise it only together with that.
- **`DATABASE_POOL_SIZE=8` is enough.** In a second run, with 32 and 200 requests at once: 517 and 699 a second with 4
  connections, 598 and 765 with 8, and 580 and 699 with 16.
- **A request takes 2 to 5 ms of a processor.** So the 500m that a Pod asks for are enough for 100 to 250 requests a
  second. It can use more when the node has some to spare.

This was on a laptop (Apple M1), which the database and the senders shared. The database didn't wait for the disk, and there was no network. What people
really open is a guess. So use the numbers to choose the limits, and not as a promise: measure again in your own
cluster. `bench/README.md` says how.

Changing the nonce key takes three deployments: the new key as the previous one, then the two swapped,
then the old one removed.

## Deploying

- The server speaks plain HTTP, so put a proxy that ends TLS in front of it, and let nothing else
  reach it. The proxy must pass the `Authorization`, `DPoP`, `DPoP-Nonce` and `WWW-Authenticate`
  headers on, and must not log the first two.
- If `PUBLIC_URL` has a path, the proxy removes it from requests. It also sends
  `/.well-known/oauth-protected-resource<path>` here unchanged.
- Run `src/main/resources/db/migration` with the user that owns the tables, before the new version
  starts. Flyway runs `afterMigrate.sql` there after the others, which gives the user of the server its rights.
  The server does not start without the tables. It only runs the migrations itself in
  [development](#development): in production it must not have a login that can change the tables, or somebody
  who breaks into it could also change the books.
- Keep Flyway transaction grouping off. V36 installs storage triggers and commits before V37 scans the
  existing rows. Deploy the API and worker only after V37 and the grants succeed. V37 adds the difference
  between source data and counters from the same snapshot, preserving concurrent increments. It still scans
  the full tables and can briefly contend with writes to the same owners. Allow time for this on large databases.
  V38 replaces most of these triggers with ones that change the counters once for each statement. It locks the
  counted tables for a moment, and gives up after 5 seconds if a long transaction is using them: then run it again.
  Once V41 has run, a server of the version before it can't read the data of users any more, and answers with errors
  until the new one has taken over. So deploy that version when few people use it. Going back to an older version
  needs the policies switched off first.

  Apply through V47 before starting this API version. If upgrading from a version that already runs personal deletions,
  drain those API instances before resuming deletion work. Older workers ignore reservation IDs and remove
  accounting keys along with personal keys.

  Check for discrepancies as the migration owner during low traffic. Both queries should return zero.

  ```sql
  SELECT count(*) FROM budget.heavy_storage_drift;
  SELECT count(*) FROM portfolio.heavy_storage_drift;
  ```

  If needed, run `SELECT budget.reconcile_heavy_storage();` or
  `SELECT portfolio.reconcile_heavy_storage();` as the owner at the default READ COMMITTED isolation level,
  then repeat the checks. Each repair scans its whole schema's affected tables.
- An index on a table in use is made with `CREATE INDEX CONCURRENTLY`, alone in its file, so that nobody
  has to wait for it. Flyway needs `FLYWAY_POSTGRESQL_TRANSACTIONAL_LOCK=false` for that, or it waits for
  itself forever. When one is cut off, it leaves an index that is not valid: remove it with
  `DROP INDEX CONCURRENTLY`, run `flyway repair`, and start the job again.
- The certificates of the authorization server and the database must be trusted by the JVM. For a
  private authority, use `-Djavax.net.ssl.trustStore`.
- Only TLS 1.3 is used: for clients at the gateway, and by the server, the jobs and the migrations for what they
  call. So the authorization server, the database, the bank and price services and the collector must support it.
  A new job in `deploy` needs `-Djdk.tls.client.protocols=TLSv1.3` in its own command.
- ES256 and PS256 signatures are checked by Amazon's native crypto library. Its jar holds the library
  of one platform: that of the computer that builds, or in the image that of the image's processor. The
  library is unpacked into the temporary folder, which must be writable.
  If it cannot be loaded, the server logs a warning and uses Java's own crypto, which is slower. That
  is always so on Alpine, where loading it would end the JVM.
- The image starts Java with `--enable-native-access=ALL-UNNAMED`. Without it, Java 25 logs a warning about that
  library, and a later version will refuse to load it.
- Limit requests at the proxy before authentication. For deployments with several OAuth clients, set
  `MAX_CONCURRENT_REQUESTS_PER_CLIENT` below `MAX_CONCURRENT_REQUESTS` based on traffic. All users
  of a single app can share one client ID. The separate per-user and heavy request limits still apply.
- Changes to bank connections and shared market data always require fresh token introspection.
  Other routes can reuse an active result for up to 10 seconds by default, measured from lookup start.
  The Kubernetes example sets `INTROSPECTION_CACHE_SECONDS=0` for all routes. If introspection is
  unavailable, requests that require a lookup return 503. Liveness stays independent of that dependency.
- Signing keys refresh every five minutes. Cached keys can remain usable for up to an hour during
  an outage. DPoP nonces last five minutes. Each proof is single use and at most 60 seconds old.
- Every answer except those of `/health` has an `X-Request-Id`, which is `requestId` in the logs. Let
  the proxy set it, and replace what clients send, so that its logs have the same one.
- The used proofs must survive a change of the database server. If its replica is behind when it
  takes over, the last proofs are forgotten, and each could be used once more until it is a minute
  old. Synchronous replication prevents that.
- Keep the clocks of the servers in sync: 10 seconds of difference are allowed.
- With the default drain, a shutdown takes at most 28 seconds. Kubernetes waits 30.

### Keycloak

Tested with Keycloak 26.8.2. This server refuses the tokens that it makes by default, so set this:

| Where | Setting | Without it |
|---|---|---|
| Realm | A client policy with the profile `fapi-2-dpop-security-profile`, for every client | Tokens are signed with RS256, which FAPI 2.0 does not allow: `AlgorithmNotAllowed` |
| Each app | Attribute `access.token.header.type.rfc9068` = `true` | `typ` is `JWT` and not `at+jwt`: `WrongType` |
| Each app | A mapper "Hardcoded claim": `client_id` with the id of this app, in the access token | The claim is missing from the tokens of users: `InvalidClaims` |
| Each app | A mapper "Audience" with your `AUDIENCE` as custom audience | `WrongAudience` |
| Each app | A mapper "Audience" with the client of this API (`CLIENT_ID`) as client audience | The introspection answers `active: false`: `Revoked` |
| The client of this API | Login with a signed JWT, and the public key of `CLIENT_PRIVATE_KEY` | The introspection is refused: 503 |
| Realm | A client scope for each scope of the routes, such as `profile:read` | 403 |
| Client scope `user-data:delete` | Nothing more, but the token needs `auth_time`. Keycloak puts it there with the client scope `basic`, which new clients have | Nobody can delete their data: 401 |
| Client scope `market-data:write` | A realm role under "Scope" (such as `market-data-editor`), given only to the service account of the program that loads prices and rates. Don't add the scope to apps for users | Keycloak gives it to every user whose app asks for it, and they can change the prices and rates of everybody |

A name such as `WrongType` is the `problem` in the log of this server. For a realm called `bank`:

```
ISSUER=https://auth.moneystack.com/realms/bank
JWKS_URI=https://auth.moneystack.com/realms/bank/protocol/openid-connect/certs
INTROSPECTION_URI=https://auth.moneystack.com/realms/bank/protocol/openid-connect/token/introspect
```

With this profile, an app must also send a DPoP proof to Keycloak's revocation endpoint. Without one Keycloak answers
400 `invalid_dpop_proof` and the token stays valid, so apps must check that answer when somebody logs out.

`sub` is Keycloak's id of the user, not the user name, so store that id as the owner of the data.

### Image

`Dockerfile` describes the image, and sbt builds it, because sbt has the jars:

```
sbt --client Docker/publishLocal   # for the processor of this computer
sbt --client Docker/publish        # for amd64 and arm64, and sends it to the registry
```

Set `RELEASE_VERSION` to the release tag and `DOCKER_REGISTRY` to the registry and optional namespace
before starting sbt. Local builds default to `registry.example.com/moneystack-api:0.1.0-SNAPSHOT`. Check
`sbt "show Docker/dockerAlias"` before publishing, especially if reusing a running sbt server. Log in with
`docker login`, and look for known vulnerabilities before publishing. The scan fails when a serious one has a fix. CI
neither builds nor scans the image, so nothing else tells you about them:

```
deploy/image/scan.sh <image>
sbt --client Docker/publish
docker buildx imagetools inspect <image>   # shows the digest for deploy/image/kustomization.yaml
```

- Build a new image regularly, also when the code is the same: each build adds the newest security updates of Ubuntu.
- `Docker/publish` shows Docker's progress as `[error]`. Only the last line says whether it worked.
- The server runs as user 1001 and cannot change its own files. It also runs with a read-only file system, if `/tmp`
  is writable and may hold programs (`--read-only --tmpfs /tmp:exec`).
- More Java options go in `JDK_JAVA_OPTIONS`. Java takes 60% of the memory limit for its objects, and `-Xmx` there
  replaces that.
- Java has only the modules that the server uses. After adding a library, run the image: the tests use the whole Java
  and do not notice a missing one.

### Kubernetes

`deploy` has everything for a cluster with a shared gateway:
[HAProxy Unified Gateway](https://github.com/haproxytech/haproxy-unified-gateway), or
[Envoy Gateway](https://gateway.envoyproxy.io) in `deploy/envoy`. Use one of them.

| Folder | What is in it |
|---|---|
| `deploy` | The API and its route, for HAProxy: 3 Pods, limits for each client address and for the requests to each Pod, `/health` hidden from outside |
| `deploy/image` | Which version runs. The API and the jobs all use it |
| `deploy/migrations` | A job that brings the tables up to date, with a database user and a namespace of its own |
| `deploy/reference-rates` | Optional: a job that loads exchange rates every day, see [Exchange rates](#exchange-rates) |
| `deploy/prices` | Optional: a job that loads prices every day, see [Prices](#prices) |
| `deploy/notifications` | Optional: a worker that sends emails and push messages, see [Notifications](#notifications) |
| `deploy/bank-sync` | Optional: a worker that connects banks and loads their transactions, see [Bank connections](#bank-connections) |
| `deploy/database` | `setup.sql` makes the database and its users |
| `deploy/monitoring` | For the Prometheus Operator: where the metrics are, and alerts |
| `deploy/platform` | The shared HAProxy. Once for each cluster, for all apps |
| `deploy/envoy` | The same API behind Envoy, with its own `platform` folder. The rest is shared |

Change these before the first time:

1. The host: `api.moneystack.com` in the `httproute.yaml` of your gateway, and `PUBLIC_URL` and `AUDIENCE` in
   `deploy/base/deployment.yaml`.
2. The addresses of the authorization server and the database in `deploy/base/deployment.yaml`, and that
   of the database in the folders of the jobs and the worker too.
3. The image in `deploy/image/kustomization.yaml`, and the matching `DOCKER_REGISTRY` for publishing. See
   [Image](#image). If the registry is private, the Pods need an `imagePullSecret`,
   in every namespace.
4. The PROXY protocol in `deploy/platform/values.yaml`, if your load balancer connects with its own address.
   Without it all clients share one limit. Turn it on at the load balancer too: with only one of the two, no
   connection works. Envoy has `numTrustedHops` in `deploy/envoy/platform/clienttraffic.yaml` instead: how many
   proxies are in front of it. Too high, and clients can choose the address that their limit counts for.
5. The namespace of your Prometheus, if it is not `monitoring`, in `deploy/base/networkpolicy.yaml`.
   The API cannot reach private addresses on port 443. If the authorization server or the bucket has one, add it
   there.

For HAProxy, follow `deploy/platform/kustomization.yaml` before installing the controller. Allow only TCP 80
and 443 at the public load balancer firewall. The chart also publishes stats on 31024. The gateway NetworkPolicy
requires an enforcing network plugin and allows stats and metrics from the `monitoring` namespace. Adjust that
namespace if needed. Check the public firewall independently, including any NodePorts.

How long a request can take:

| | Handler | HAProxy | Envoy |
| --- | --- | --- | --- |
| Ordinary requests | 10s | 35s | 35s |
| Uploading a file | 95s | 35s | 105s |
| Downloading a file | 45s | 60s | 60s |

The handler's time ends when its answer starts, so sending a file is not part of it. HAProxy counts the time in which
the server sends nothing after it has the whole request. Envoy counts the whole request. A rolling shutdown can
interrupt long requests.

HAProxy counts the requests of an IP address separately for downloads (50 per 10s) and for everything else (500 per
10s), and each replica counts on its own. Envoy has one limit for everything.
Tune these starting values against traffic. After an upgrade, when the new routes are accepted, delete the unused
HAProxy Backends `moneystack-api-long` and `moneystack-api-provider` in the namespace of the API.

Then once, in this order. The gateway also needs the secret `wildcard-moneystack-com` with the TLS
certificate, in the namespace `infra`:

```
kubectl apply -k deploy/platform            # after installing HAProxy, see its kustomization.yaml
psql -h <database> -U postgres -f deploy/database/setup.sql
kubectl apply -f deploy/base/namespace.yaml -f deploy/migrations/namespace.yaml
kubectl create secret generic moneystack-api -n moneystack-api \
  --from-file=client-private-key=<file with the private JWK> \
  --from-literal=dpop-nonce-key="$(openssl rand -base64 32)" \
  --from-literal=database-password=<password of moneystack_api>
kubectl create secret generic moneystack-api-migrations -n moneystack-api-migrations \
  --from-literal=database-password=<password of moneystack_api_owner>
kubectl apply -k deploy/monitoring          # with the Prometheus Operator
```

And for each version, after changing the image:

```
kubectl delete job moneystack-api-migrations -n moneystack-api-migrations --ignore-not-found
kubectl apply -k deploy/migrations
kubectl wait -n moneystack-api-migrations --for=condition=complete --timeout=5m job/moneystack-api-migrations
kubectl apply -k deploy
kubectl rollout status -n moneystack-api deployment/moneystack-api
```

- The migrations have a namespace of their own, `moneystack-api-migrations`, because of the login of the user that
  owns the tables. Whoever may start a Pod in a namespace can read every secret there, so with one namespace,
  rights for the API would also be rights to change the books. Give as few people and programs as possible
  rights there, ideally only the one that deploys. An administrator of the whole cluster can still read it.
- After a change to the gateway, look for `ERROR` and `WARN` in the log of HAProxy: when it refuses a
  configuration it goes on with the old one, and when a namespace is not listed in `platform/hugconf.yaml` it
  leaves out the limit for each client.
- With Envoy, use `deploy/envoy/platform` and `deploy/envoy` in these commands.
- A changed secret is only read by new Pods: `kubectl rollout restart -n moneystack-api deployment/moneystack-api`.
- For a private certificate authority, mount a trust store and name it in `JDK_JAVA_OPTIONS`
  (`-Djavax.net.ssl.trustStore=...`), and for the migrations add it to what
  `JAVA_ARGS` already has.
- Between the gateway and the Pods requests are not encrypted: see [What is encrypted](#what-is-encrypted).
- Each Pod opens up to `DATABASE_POOL_SIZE` connections, and `setup.sql` allows 48 together.

### Exchange rates

`moneystack.job.ReferenceRateJob` copies the reference rates of the
[European Central Bank](https://www.ecb.europa.eu/stats/policy_and_exchange_rates/euro_reference_exchange_rates/html/index.en.html)
to the budget and the portfolio. They are free and need no account. After `setup.sql` and the migrations:

```
kubectl apply -f deploy/reference-rates/namespace.yaml
kubectl create secret generic moneystack-api-reference-rates -n moneystack-api-reference-rates \
  --from-literal=database-password=<password of moneystack_api_rates>
kubectl apply -k deploy/reference-rates
kubectl create job first-run -n moneystack-api-reference-rates --from=cronjob/moneystack-api-reference-rates
```

- A database that was made before this job does not have its user yet. Add it, and then run the job with the
  migrations again, which gives it its rights:

  ```sql
  CREATE ROLE moneystack_api_rates LOGIN CONNECTION LIMIT 2;
  \password moneystack_api_rates
  GRANT CONNECT ON DATABASE moneystack_api TO moneystack_api_rates;
  ```
- Each run loads the last 90 days, so a day that failed is made up for by the next run. Amounts before the first rate
  are converted with that first rate. For older transactions, set `RATES_SINCE` to a date such as `2020-01-01` for one
  run. It then loads that day and all later ones, from a file of 8 MB with the rates since 1999. Not earlier than you
  need: a report reads every day of its currencies.
- It is a job and not a part of the server, so the server needs no way to the internet for it. Its database user can
  only read, add and correct exchange rates.
- It replaces a rate of the euro that you sent for the same day. A rate of the pair itself, such as pounds to dollars,
  is always used before the way through the euro, also when it is older. So use either the job or a program of your own.
- The bank publishes the rates for information, not for payments. The books of the company do not use them: there an
  accountant enters each rate.
- A run fails, with status 1 and the cause in the log, when the file has a mistake or was not updated for 10 days. Then
  nothing is changed. The alert `ReferenceRatesOld` needs kube-state-metrics.

### Prices

`moneystack.job.PriceJob` loads the prices of all assets that have a source, from Yahoo Finance (shares, funds, metals,
indexes) and CoinGecko (crypto currencies). Neither needs an account. It is set up like the job with the
[exchange rates](#exchange-rates): the folder is `deploy/prices`, the namespace and its secret are
`moneystack-api-prices`, and the database user is `moneystack_api_prices`.

- **Yahoo has no official interface and gives no permission for this in writing.** It can change or refuse at any time.
  If that is not good enough for you, set `YAHOO_FINANCE_ENABLED` to `false` and send prices with a program of your own.
- `COINGECKO_API_KEY` is a key of CoinGecko's free plan. Without one, it answers fewer requests a minute, so a run with
  many coins takes longer. It has the last 365 days only.
- A price is the one that was paid on that day, not adjusted for later splits: those are activities here. Yahoo adjusts
  its prices, and the job undoes that.
- Prices in pence (London), cents (Johannesburg) and agorot (Tel Aviv) become pounds, rand and shekels.
- Each run loads what is missing since the last one. An asset with a problem doesn't stop the others. When nothing at
  all works with one provider, the run fails, and after 3 days the alert `PricesOld` says so.
- Its database user can read the currency of an asset, but not its name or whose it is.

### Notifications

`moneystack.job.NotificationWorker` runs all the time. Every 10 seconds it sends what is waiting, and every 15 minutes it looks
for payments that are due soon and prices that were reached. Emails go through [Resend](https://resend.com), which needs
an account and a domain that was verified there. Push messages go directly to the push services of Apple, Google,
Microsoft and Mozilla, and need a pair of keys, but no account:

```
openssl ecparam -genkey -name prime256v1 -noout -out vapid.pem
openssl ec -in vapid.pem -pubout -outform DER | tail -c 65 | base64 | tr '/+' '_-' | tr -d '=\n'            # public
openssl ec -in vapid.pem -outform DER | tail -c +8 | head -c 32 | base64 | tr '/+' '_-' | tr -d '=\n'      # private
kubectl apply -f deploy/notifications/namespace.yaml
kubectl create secret generic moneystack-api-notifications -n moneystack-api-notifications \
  --from-literal=database-password=<password of moneystack_api_notifications> \
  --from-literal=resend-api-key=<key of Resend> \
  --from-literal=vapid-private-key=<private key>
kubectl apply -k deploy/notifications
```

- Put the public key into `deploy/notifications/deployment.yaml` and `deploy/base/deployment.yaml`. Keep the pair: with
  a new one, every user has to turn push messages on again.
- Emails and push messages can each be left out, with all of their settings.
- The database user is `moneystack_api_notifications`. If the database is older, add it as for the
  [exchange rates](#exchange-rates).
- A message is written down in the transaction of the change that it is about (`notification.deliveries`), so none is
  lost. When sending fails, it is tried 8 times within about a day. When the worker stops between sending and writing
  that down, a message can come twice; Resend and the browsers leave the second one out in most cases.
- An invitation doesn't show the name of the account, which a stranger could use to write to our users.
- Browsers can only be on the push services that `PushEndpoint` lists, and the worker connects to no address inside
  the network: otherwise a user could make it call our own servers.

### Attachments

The files of transactions go into a bucket of any provider with the interface of Amazon S3. Set the four settings
`ATTACHMENTS_S3_...`: the commented lines in `deploy/base/deployment.yaml`, and the two keys in the secret
`moneystack-api` as `attachments-access-key-id` and `attachments-secret-access-key`.

- The bucket must be private. The keys need only to read, write and delete objects under `attachments/`.
- The endpoint is called with the bucket in the path (`https://endpoint/bucket/attachments/<id>`).
- The bucket has nothing but ids and contents. Whose they are and what they are called is in the database, so back up
  both.
- The server looks at the first bytes of a file to see what it is, but not for viruses.
- Files that nobody needs any more, also those of uploads that broke off, are deleted every hour.
- It was tested with a server that answers like S3 and with the examples for signatures in Amazon's documentation, but
  not yet with a real bucket.

### Bank connections

The API stores what users enter and answers at once. Everything that needs a provider is done by
`moneystack.job.BankSyncWorker` (`deploy/bank-sync`), in its own namespace and with a database user that can do less
(`moneystack_api_bank_sync`). It looks every 5 seconds for a bank to connect, and loads the transactions twice a day.
Without the worker no bank is connected. Several can run at once: each reserves its connections with `SKIP LOCKED`.

```
 User            API               PostgreSQL            Worker            Provider
  |   token       |                    |                    |                  |
  |-------------->|  encrypted token   |                    |                  |
  |   202         |------------------->|                    |                  |
  |<--------------|                    |  reserve           |                  |
  |               |                    |<-------------------|  token           |
  |               |                    |                    |----------------->|
  |               |                    |  the new token     |  another token   |
  |               |                    |<-------------------|<-----------------|
  |   the list    |                    |  the accounts      |                  |
  |-------------->|------------------->|<-------------------|                  |
```

- Some tokens work only once. So a worker that has to stop first stores what the provider answers, for which it gets
  160 seconds (`terminationGracePeriodSeconds`). If a worker is killed in between, the provider refuses the token
  afterwards, and the user is asked for a new one.
- In an upgrade that changes both, start the new worker before the new API: until then new banks stay at `connecting`.

```
KEY="$(openssl rand -base64 32)"
kubectl patch secret moneystack-api -n moneystack-api \
  -p "{\"stringData\":{\"bank-tokens-key\":\"$KEY\"}}"
kubectl apply -f deploy/bank-sync/namespace.yaml
kubectl create secret generic moneystack-api-bank-sync -n moneystack-api-bank-sync \
  --from-literal=database-password=<password of moneystack_api_bank_sync> \
  --from-literal=bank-tokens-key="$KEY"
kubectl apply -k deploy/bank-sync
```

Then take the comment signs off `BANK_TOKENS_KEY` in `deploy/base/deployment.yaml`.

The worker uses `DATABASE_POOL_SIZE` (6 in the manifest, 8 when unset). The 18-connection role limit
allows two workers plus one surge pod at six connections each. For an existing role, run
`ALTER ROLE moneystack_api_bank_sync CONNECTION LIMIT 18;` as an administrator before scaling.
Reserve additional capacity for terminating pods or simultaneous jobs if they overlap. Check PostgreSQL's
total connection budget before increasing the limit.

- With a token, somebody can read the accounts of a user, but move no money. The tokens are encrypted with AES-256-GCM
  before they are stored, each for its own connection, and are in no answer and no log.
- The address of a SimpleFIN server comes from the user, so the worker only connects to public addresses for it.
  Use `PublicHttpClient` for every address that a user can choose, and never `HttpClient.verifying`.
- A round loads what came since the last one and 14 days before that, because banks are sometimes late. The first one
  goes in parts: Monobank answers one request a minute, and one account for a month at a time.
- An account that can't be loaded, such as a closed one, is left out until the next round, and the others go on. The
  connection shows the problem until that account works again or is no longer linked.
- The providers were not tried with real accounts. The tests use answers in the form that their documentation shows.

#### Rotating bank token keys

Enable both key settings in the API and worker manifests. Update the secrets in both namespaces and restart
both deployments at each step. Wait for all old pods to terminate before continuing. Environment variables
do not change in running containers when a Secret changes.

1. Keep the old key in `BANK_TOKENS_KEY` and put the new key in `BANK_TOKENS_PREVIOUS_KEY`, the fallback
   for reads. All pods must accept both keys before any pod starts writing with the new key.
2. Swap the settings on both deployments. New writes use the new key. Keep both keys available during rollback.
3. After the rollout, run `moneystack.job.BankTokenRotationJob` once with the worker image and environment.
   It also visits unlinked, paused and storage-limited connections. Updates compare the stored ciphertext
   before replacing it. A second pass verifies every row with the active key. To create a Job from the
   deployed worker with `jq`, run the following after confirming the worker's active key is the new key.

   ```sh
   kubectl get deployment moneystack-api-bank-sync -n moneystack-api-bank-sync -o json |
     jq '{apiVersion:"batch/v1", kind:"Job",
          metadata:{generateName:"rotate-bank-tokens-", namespace:.metadata.namespace},
          spec:{backoffLimit:0, template:.spec.template}}
         | .spec.template.spec.restartPolicy = "Never"
         | .spec.template.spec.containers[0] |=
           (del(.livenessProbe, .readinessProbe, .startupProbe)
            | .command[-1] = "moneystack.job.BankTokenRotationJob"
            | (.env[] | select(.name == "DATABASE_POOL_SIZE").value) = "1")' |
     kubectl create -f -
   ```

4. Wait for the Job to complete successfully. On failure keep both keys, check the logs, correct the settings
   and rerun the Job. Only after verification remove the fallback from both deployments. Retain the old key
   separately for backups that still require it.

A local decryption error is retryable. Only provider refusals count toward disabling a connection.

### What is encrypted

With the files in `deploy`, everything that leaves the cluster is encrypted. Inside it, 2 to 5 are not:

```
                                  ┌────────────────────────┐
                                  │ Client                 │
                                  └────────────────────────┘
                                              │
                                              │ 1  ENCRYPTED  TLS 1.3
                                              ▼
                                  ┌────────────────────────┐
                                  │ Load balancer          │
                                  │ passes TLS through     │
                                  └────────────────────────┘
                                              │
                                              │ 1  the same TLS connection
                                              ▼
                                  ┌────────────────────────┐
                                  │ Gateway                │
                                  │ HAProxy or Envoy       │
                                  │ TLS ends here          │
                                  └────────────────────────┘
                                              │
                                              │ 2  PLAIN  HTTP, port 8080
                                              ▼
┌──────────────┐ 3  PLAIN  9464   ┌────────────────────────┐              ┌──────────────────┐
│ Prometheus   │─────────────────►│ API Pod                │ 6 ENCRYPTED  │ Authorization    │
└──────────────┘                  │                        │─────────────►│ server           │
                                  │                        │              └──────────────────┘
                                  │                        │
┌──────────────┐ 4  PLAIN  8080   │                        │
│ kubelet      │─────────────────►│                        │ 7 ENCRYPTED  ┌──────────────────┐
│ same node    │                  │                        │─────────────►│ PostgreSQL       │
└──────────────┘                  │                        │              └──────────────────┘
                                  │                        │                        ▲
┌──────────────┐ 5  PLAIN  53     │                        │      8 ENCRYPTED       │
│ Cluster DNS  │◄─────────────────│                        │              ┌──────────────────┐
└──────────────┘                  └────────────────────────┘              │ Migration job    │
                                                                          └──────────────────┘
```

| | What it carries | Encrypted | Notes |
|---|---|---|---|
| 1 | Tokens, proofs, customer data | Yes | The load balancer must pass TLS through. Port 80 only redirects to HTTPS |
| 2 | Tokens, proofs, customer data | **No** | Encrypt it if you do not fully trust the cluster's network |
| 3 | Metrics, no tokens | No | The network policy lets in only the namespace of Prometheus |
| 4 | Health checks, no secrets | No | Stays on one machine |
| 5 | Names of hosts | No | 6, 7 and 8 check certificates, so a false answer cannot impersonate those servers |
| 6 | Tokens to check, signing keys | Yes | The certificate is checked. The bucket for [attachments](#attachments) is called in the same way, and so are the providers of [bank connections](#bank-connections), by their worker |
| 7 | Used proofs, database password | Yes | Verified in production. Only development allows `DATABASE_TLS=disabled` |
| 8 | Tables, password of their owner | Yes | The certificate is checked. The job with the [exchange rates](#exchange-rates) connects to the database in the same way, and to the bank over HTTPS. So do those with the [prices](#prices) and the [notifications](#notifications) |

Someone who can read 2 sees customer data. A stolen token alone is of little use, because each new request
needs a proof signed with the client's key. Someone who can also change the traffic could alter bodies and
answers, which DPoP does not protect, or stop a request and send it once themselves. The network policy
limits who may connect, but it encrypts nothing.

To encrypt 2, use one of these:

- **The encryption of your network plugin**, such as WireGuard in Cilium. A setting of the cluster, without a
  change here. It covers traffic between machines, not between two Pods on the same one.
- **A service mesh.** It also makes both sides prove who they are, but is one more system to run.
- **TLS in the Pod.** The server cannot do this yet. It needs code, a certificate and its renewal, probes over
  HTTPS, and settings in the gateway.

## Logs

Each line is a JSON object. These two say who used the API and how:

| Message | When | Also has |
|---|---|---|
| `Request answered` | A request with a valid token, proof and scope | `subject`, `clientId`, `tokenId` (the `jti`), `method`, `route`, `status`. `cancelled` when it took too long or the client hung up, `failed` for a mistake of ours |
| `Request refused` | One without them | `problem`, `method`, `route`, `status`, and who sent it if the token was valid, for example when a stolen one is tried without its key |

- `route` is the pattern, such as `/portfolio/accounts/{id}`. The address, the body, tokens and proofs are never
  logged.
- In each second at most 100 refusals without a valid token are logged, and 100 with one. The next line says in
  `skipped` how many were left out. The metrics count all of them.
- `subject` is about a person, so decide who can read the logs and how long they are kept.

## Metrics

Prometheus reads them from `http://<server>:9464/metrics`. That port has no login, so let only
Prometheus reach it: do not publish it, and in Kubernetes use a `NetworkPolicy`. The metrics hold no
tokens, and nothing that a client sent. They can still be read while the server drains.

| Metric | Labels | What it says |
|---|---|---|
| `http_request_duration_seconds` | `route`, `method`, `status` | Requests and how long they took. `_count` is their number. `/health` is not in it, nor what is refused before a route is chosen, such as a body that is too large |
| `http_requests_active` | `route`, `method` | Requests that are worked on now |
| `requests_refused_total` | `error`, `problem` | Why requests were refused, such as `InvalidToken` and `Expired`. `UseDpopNonce` is normal: every client starts with it |
| `dependency_call_duration_seconds` | `dependency`, `result` | Calls to `database`, `introspection` and `signing_keys`: `ok`, `failed` or `cancelled` |
| `signing_keys_loaded_timestamp_seconds` | | When the keys of the authorization server were last loaded |
| `database_connections_active`, `_max` | | Use of the connection pool. Only with PostgreSQL |
| `user_deletions_total`, `user_deletions_failed_total` | | Users whose data was deleted, and tries that failed and are made again after 15 minutes |
| `jvm_*`, `process_*` | | Memory, garbage collection, threads and open files |

Alerts to start with are in `deploy/monitoring/prometheusrule.yaml`. Their limits are starting values, so
adjust them to your traffic.

Worker liveness measures loop progress. Compare `bank_sync_attempts_total` with
`bank_sync_rounds_total` by provider and outcome to check actual processing. `bank_setups_total` counts
the connections that were made, by provider and outcome. The staging alert assumes
a 160 MiB temporary volume. It measures upload files, including abandoned ones, every 30 seconds.

The alerts about banks and deletions have tests. CI doesn't run them, so run them after a change, with Docker:
`deploy/monitoring/tests/run.sh`.

The slowest 1% of the requests of each route:
`histogram_quantile(0.99, sum by (le, route) (rate(http_request_duration_seconds_bucket[5m])))`.

## Development

```
sbt --client test
sbt --client run
sbt --client Docker/publishLocal   # the Docker image
```

The tests need Docker, for PostgreSQL.

For `run`, make a database once. The script asks for a new password for each of the three users:

```
docker run -d --name moneystack-db -p 127.0.0.1:5432:5432 -e POSTGRES_PASSWORD=<a password> \
  -v "$PWD/deploy/database:/database:ro" postgres:19.0-alpine
docker exec -it moneystack-db psql -U postgres -f /database/setup.sql
```

Then start the server with these [settings](#settings) and the ones that have no default:

```
ENVIRONMENT=development
DATABASE_HOST=localhost
DATABASE_TLS=disabled
DATABASE_NAME=moneystack_api
DATABASE_USER=moneystack_api
DATABASE_PASSWORD=<its password>
DATABASE_OWNER=moneystack_api_owner
DATABASE_OWNER_PASSWORD=<its password>
```

It brings the tables up to date each time it starts, with the same files as the job in production, so a new
migration only needs a restart. After you delete or rename one, run `sbt --client clean`, because sbt keeps the old
file in its output.

GitHub runs them on Java 21 and 25 for every push and pull request to `main`
(`.github/workflows/ci.yml`). In the branch protection, require the check `CI passed`.

Nothing warns about known vulnerabilities in the libraries: GitHub cannot read an sbt build. The scan of
the [image](#image) finds them, so run it regularly.

`sbt --client "Test/runMain resourceserver.ResourceServerLoadTest"`, in the project of the server library,
measures how many requests per second the server answers to `GET /me`. It takes about a minute, and is not one of the tests. On an Apple M1 that also ran the client and the database, with 64 connections:

| Signatures checked by | Requests per second | Slowest 1% |
|---|---|---|
| Java | 3,000 to 3,300 | over 41 to 61 ms |
| The native library | 4,100 to 6,400 | over 36 to 82 ms |

The database of this test does not wait for the disk, so a real one is slower.

[bench](bench/README.md) measures the reports, with the data of a user who has nearly as much as one may store, and
compares two versions.

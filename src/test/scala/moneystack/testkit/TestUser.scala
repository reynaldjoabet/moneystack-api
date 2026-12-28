package moneystack.testkit

import zio.Task

import resourceserver.testkit.TestHttpClient.Reply
import resourceserver.testkit.TestResourceServer

/**
  * Calls the API as `name`, with a token for `scopes`.
  */
final class TestUser(server: TestResourceServer, name: String, scopes: String) {

  def apply(method: String, path: String, body: String = ""): Task[Reply] =
    server.call(method, path, scopes, body, name)

}

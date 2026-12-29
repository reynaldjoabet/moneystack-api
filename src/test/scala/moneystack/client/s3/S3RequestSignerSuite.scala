package moneystack.client.s3

import java.time.Instant

import zio.Config

import munit.FunSuite
import resourceserver.model.HttpsUrl

/**
  * With the examples in Amazon's documentation of Signature Version 4 for S3.
  */
class S3RequestSignerSuite extends FunSuite {

  private val s3RequestSigner = S3RequestSigner(
    S3Config(
      HttpsUrl("https://examplebucket.s3.amazonaws.com"),
      BucketName("examplebucket"),
      S3Region("us-east-1"),
      S3AccessKeyId("AKIAIOSFODNN7EXAMPLE"),
      Config.Secret("wJalrXUtnFEMI/K7MDENG/bPxRfiCYEXAMPLEKEY")
    )
  )

  private val now = Instant.parse("2013-05-24T00:00:00Z")

  test("signs a GET as Amazon does") {
    val headers = s3RequestSigner.headers(
      "GET",
      HttpsUrl("https://examplebucket.s3.amazonaws.com/test.txt"),
      Array.empty,
      now,
      Map("range" -> "bytes=0-9")
    )
    assertEquals(
      headers("authorization"),
      "AWS4-HMAC-SHA256 Credential=AKIAIOSFODNN7EXAMPLE/20130524/us-east-1/s3/aws4_request," +
        "SignedHeaders=host;range;x-amz-content-sha256;x-amz-date," +
        "Signature=f0e8bdb87c964420e857bd35b5d6ed310bd44f0170aba48dd91039c6036bdb41"
    )
  }

  test("signs a PUT with its content as Amazon does") {
    val headers = s3RequestSigner.headers(
      "PUT",
      HttpsUrl("https://examplebucket.s3.amazonaws.com/test%24file.text"),
      "Welcome to Amazon S3.".getBytes,
      now,
      Map(
        "date"                -> "Fri, 24 May 2013 00:00:00 GMT",
        "x-amz-storage-class" -> "REDUCED_REDUNDANCY"
      )
    )
    assert(
      headers("authorization").endsWith(
        "Signature=98ad721746da40c64f1a55b78f14c238d841ea1380cd77a1b5971af0ece108bd"
      ),
      headers("authorization")
    )
  }

}

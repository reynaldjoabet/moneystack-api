package moneystack.client.s3

import java.net.URI
import java.nio.charset.StandardCharsets.UTF_8
import java.security.MessageDigest
import java.time.{Instant, ZoneOffset}
import java.time.format.DateTimeFormatter
import java.util.HexFormat

import resourceserver.model.HttpsUrl
import javax.crypto.spec.SecretKeySpec
import javax.crypto.Mac

/**
  * Signs requests as Amazon's services want it (Signature Version 4, in one piece). The signature
  * covers the content too, so nobody can change it on the way.
  */
final class S3RequestSigner(s3Config: S3Config) {

  import S3RequestSigner.*

  /**
    * The headers to send with the request, without `Host`.
    *
    * @param url
    *   without a query, and with nothing in it that has to be encoded
    * @param headers
    *   others to send and sign, with their names in lower case
    */
  def headers(
      method: String,
      url: HttpsUrl,
      content: Array[Byte],
      now: Instant,
      headers: Map[String, String] = Map.empty
  ): Map[String, String] =
    headersWithHash(method, url, hex(sha256(content)), now, headers)

  /**
    * Signs using a pre-computed lowercase hex SHA-256 hash so large payloads can be streamed
    * without holding the full byte array in heap.
    */
  def headersWithHash(
      method: String,
      url: HttpsUrl,
      contentHash: String,
      now: Instant,
      headers: Map[String, String] = Map.empty
  ): Map[String, String] = {
    val address        = URI.create(url)
    val signingTimeUtc = now.atZone(ZoneOffset.UTC)
    val time           = Time.format(signingTimeUtc)
    val day            = Day.format(signingTimeUtc)
    val sent           = headers ++ Map("x-amz-content-sha256" -> contentHash, "x-amz-date" -> time)
    val signed         =
      (sent + ("host" -> address.getRawAuthority)).toList.sortBy((headerName, _) => headerName)
    val names   = signed.map((headerName, _) => headerName).mkString(";")
    val request = List(
      method,
      address.getRawPath,
      "",
      signed.map((name, value) => s"$name:${value.trim}\n").mkString,
      names,
      contentHash
    ).mkString("\n")
    val scope     = s"$day/${s3Config.region}/s3/aws4_request"
    val toSign    = s"$Algorithm\n$time\n$scope\n${hex(sha256(request.getBytes(UTF_8)))}"
    val signature = hex(hmacSHA256(signingKey(day), toSign))
    sent + ("authorization" ->
      s"$Algorithm Credential=${s3Config.accessKeyId}/$scope,SignedHeaders=$names,Signature=$signature")
  }

  private def signingKey(day: String): Array[Byte] =
    List(day, s3Config.region, "s3", "aws4_request").foldLeft(
      s"AWS4${s3Config.secretAccessKey.stringValue}".getBytes(UTF_8)
    )(hmacSHA256)

}

object S3RequestSigner {

  private val Algorithm = "AWS4-HMAC-SHA256"

  private val Time = DateTimeFormatter.ofPattern("yyyyMMdd'T'HHmmss'Z'")
  private val Day  = DateTimeFormatter.ofPattern("yyyyMMdd")

  private def hex(bytes: Array[Byte]): String = HexFormat.of.formatHex(bytes)

  private def sha256(bytes: Array[Byte]): Array[Byte] =
    MessageDigest.getInstance("SHA-256").digest(bytes)

  private def hmacSHA256(key: Array[Byte], text: String): Array[Byte] = {
    val mac = Mac.getInstance("HmacSHA256")
    mac.init(SecretKeySpec(key, "HmacSHA256"))
    mac.doFinal(text.getBytes(UTF_8))
  }

}

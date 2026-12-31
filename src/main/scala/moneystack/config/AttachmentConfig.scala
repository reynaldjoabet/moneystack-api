package moneystack.config

import java.nio.file.{InvalidPathException, Path}

import zio.Config

import moneystack.client.s3.{BucketName, S3AccessKeyId, S3Config, S3Region}
import resourceserver.config.SettingReader
import resourceserver.model.HttpsUrl

/**
  * Where the files of transactions are.
  */
enum AttachmentConfig {

  case InBucket(s3Config: S3Config)

  /**
    * For development, or for a single server with a disk of its own.
    */
  case InDirectory(directory: Path)

}

object AttachmentConfig {

  private val DirectorySetting = "ATTACHMENTS_DIR"
  private val EndpointSetting  = "ATTACHMENTS_S3_ENDPOINT"
  private val BucketSetting    = "ATTACHMENTS_S3_BUCKET"
  private val RegionSetting    = "ATTACHMENTS_S3_REGION"
  private val KeyIdSetting     = "ATTACHMENTS_S3_ACCESS_KEY_ID"
  private val SecretSetting    = "ATTACHMENTS_S3_SECRET_ACCESS_KEY"

  private val directory: Config[Option[Path]] =
    SettingReader
      .text(DirectorySetting)(text =>
        try
          Option(Path.of(text)).filter(_.isAbsolute).toRight("Should be the whole path of a folder")
        catch { case _: InvalidPathException => Left("Should be the whole path of a folder") }
      )
      .optional

  private val s3Config: Config[Option[S3Config]] =
    (SettingReader
      .text(EndpointSetting)(text =>
        HttpsUrl
          .either(text)
          .filterOrElse(
            url => !url.endsWith("/") && !url.contains("?"),
            "Should not end with a slash or have a query"
          )
      )
      .optional ++ SettingReader.text(BucketSetting)(BucketName.either).optional ++
      SettingReader.text(RegionSetting)(S3Region.either).withDefault(S3Region("auto")) ++
      SettingReader.text(KeyIdSetting)(S3AccessKeyId.either).optional ++
      SettingReader
        .secret(SecretSetting)(text =>
          Either.cond(text.nonEmpty, Config.Secret(text), "Should not be empty")
        )
        .optional).mapOrFail {
      case (None, None, _, None, None)                                       => Right(None)
      case (Some(endpoint), Some(bucket), region, Some(keyId), Some(secret)) =>
        Right(Some(S3Config(endpoint, bucket, region, keyId, secret)))
      case (endpoint, bucket, _, keyId, secret) =>
        Left(
          SettingGroup.incomplete(
            EndpointSetting -> endpoint.isDefined,
            BucketSetting   -> bucket.isDefined,
            KeyIdSetting    -> keyId.isDefined,
            SecretSetting   -> secret.isDefined
          )
        )
    }

  /**
    * None when there is no place for files.
    */
  val config: Config[Option[AttachmentConfig]] =
    (directory ++ s3Config).mapOrFail {
      case (Some(_), Some(_)) =>
        Left(
          SettingReader.invalidSetting(
            DirectorySetting,
            s"Should not be set together with $BucketSetting"
          )
        )
      case (Some(directory), None) => Right(Some(InDirectory(directory)))
      case (None, s3Config)        => Right(s3Config.map(InBucket(_)))
    }

}

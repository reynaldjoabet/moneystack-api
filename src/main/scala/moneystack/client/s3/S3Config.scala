package moneystack.client.s3

import zio.Config

import resourceserver.model.HttpsUrl

/**
  * A bucket of Amazon S3, or of another service that works like it, such as Cloudflare R2 or
  * Hetzner.
  *
  * @param endpoint
  *   without the bucket, and without a slash at the end
  * @param region
  *   `auto` for services that have none
  */
final case class S3Config(
    endpoint: HttpsUrl,
    bucket: BucketName,
    region: S3Region,
    accessKeyId: S3AccessKeyId,
    secretAccessKey: Config.Secret
)

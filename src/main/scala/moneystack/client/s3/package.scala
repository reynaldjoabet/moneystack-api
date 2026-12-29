package moneystack.client.s3

import io.github.iltotore.iron.*
import io.github.iltotore.iron.constraint.all.*

type BucketName = BucketName.T
object BucketName extends RefinedSubtype[String, Match["^[a-z0-9][a-z0-9.-]{1,61}[a-z0-9]$"]]

type S3Region = S3Region.T
object S3Region extends RefinedSubtype[String, Match["^[a-z0-9-]{1,40}$"]]

/**
  * The public half of the credentials: it is in every request.
  */
type S3AccessKeyId = S3AccessKeyId.T
object S3AccessKeyId extends RefinedSubtype[String, Match["^[A-Za-z0-9_-]{3,128}$"]]

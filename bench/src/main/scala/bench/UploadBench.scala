package bench

import java.util.concurrent.TimeUnit

import zio.{Chunk, Runtime, Unsafe, ZIO}
import zio.stream.ZStream

import moneystack.attachments.StagedUpload
import org.openjdk.jmh.annotations.*
import resourceserver.model.ByteLimit

/**
  * Stage the same 1 MiB upload with different network chunk sizes, including file cleanup.
  */
@State(Scope.Thread)
@BenchmarkMode(Array(Mode.AverageTime))
@OutputTimeUnit(TimeUnit.MILLISECONDS)
class UploadBench {

  @Param(Array("1024", "8192", "65536"))
  var chunkBytes: Int = 0

  private val size    = 1024 * 1024
  private val runtime = Runtime.default

  private lazy val upload = {
    val chunk  = Chunk.fromArray(Array.tabulate(chunkBytes)(_.toByte))
    val source = ZStream.fromChunks(List.fill(size / chunkBytes)(chunk)*)
    ZIO.scoped(StagedUpload.fromStream(source, ByteLimit.assume(size)))
  }

  @Benchmark
  def stage(): String = Unsafe.unsafe { implicit unsafe =>
    val staged = runtime.unsafe.run(upload).getOrThrowFiberFailure()
    require(staged.sizeBytes == size.toLong)
    staged.sha256Hex
  }

}

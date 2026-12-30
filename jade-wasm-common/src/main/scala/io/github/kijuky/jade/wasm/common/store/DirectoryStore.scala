package io.github.kijuky.jade.wasm.common.store

import io.github.kijuky.jade.wasm.common.AgentStore
import scodec.bits.ByteVector

import java.io.FileOutputStream
import java.nio.channels.ClosedByInterruptException
import java.nio.channels.FileChannel
import java.nio.channels.OverlappingFileLockException
import java.nio.file.Files
import java.nio.file.Path
import java.nio.file.StandardCopyOption
import java.nio.file.StandardOpenOption
import scala.jdk.CollectionConverters.*
import scala.util.Try
import scala.util.Using

/** ファイルに残します。別の名前で書き終えてから名前を変えるので、途中で落ちても、前の中身か新しい中身のどちらかが残ります。
  *
  * @param lock 閉じるまで持っておくロックです
  */
private[common] final class DirectoryStore private (
    directory: Path,
    lock: FileChannel
) extends AgentStore {
  override def read(): Map[String, ByteVector] =
    Using.resource(Files.list(directory))(files => {
      files
        .iterator()
        .asScala
        .filterNot(file => {
          val name = file.getFileName.toString
          name == DirectoryStore.Lock || name.endsWith(
            DirectoryStore.Unfinished
          )
        })
        .map(file => {
          file.getFileName.toString -> ByteVector.view(Files.readAllBytes(file))
        })
        .toMap
    })

  override def write(key: String, data: ByteVector): Unit = {
    val unfinished = directory.resolve(key + DirectoryStore.Unfinished)
    // FileChannel は、書いている間にスレッドが割り込まれると閉じてしまうので、使いません
    Using.resource(FileOutputStream(unfinished.toFile))(file => {
      data.copyToStream(file)
      file.getFD.sync()
    })
    Files.move(
      unfinished,
      directory.resolve(key),
      StandardCopyOption.ATOMIC_MOVE,
      StandardCopyOption.REPLACE_EXISTING
    )
    sync()
  }

  override def remove(key: String): Unit = {
    if (Files.deleteIfExists(directory.resolve(key))) sync()
  }

  override def close(): Unit = {
    lock.close()
  }

  // 名前を変えたことも、ディスクに書きます。Windows のように、ディレクトリーを開けない所では、OS に任せます
  private def sync(): Unit = {
    Try(FileChannel.open(directory, StandardOpenOption.READ)).foreach(
      opened => {
        try Using.resource(opened)(_.force(true))
        catch {
          case _: ClosedByInterruptException =>
            // 書き終えてから、割り込みを戻します
            Thread.interrupted()
            sync()
            Thread.currentThread.interrupt()
        }
      }
    )
  }
}

private[common] object DirectoryStore {
  private val Lock = "lock"
  private val Unfinished = ".tmp"

  def open(path: Path): DirectoryStore = {
    val directory = Files.createDirectories(path)
    val lock =
      FileChannel.open(
        directory.resolve(Lock),
        StandardOpenOption.CREATE,
        StandardOpenOption.WRITE
      )
    val taken =
      try Option(lock.tryLock())
      catch { case _: OverlappingFileLockException => None }
    if (taken.isEmpty) {
      lock.close()
      throw IllegalStateException(s"$path is used by another host")
    }
    new DirectoryStore(directory, lock)
  }
}

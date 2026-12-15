// SPDX-License-Identifier: Apache-2.0

package svsim.internal

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.security.MessageDigest
import scala.jdk.CollectionConverters._

/** Internal hashing utilities shared by svsim and ChiselSim.
  *
  * This is not a stable public API.
  */
object Hashing {

  private val HexDigits = "0123456789abcdef"

  /** Create a new SHA-256 [[MessageDigest]]. */
  def newDigest(): MessageDigest = MessageDigest.getInstance("SHA-256")

  /** Update `digest` with `value` encoded as UTF-8, followed by a separator
    * byte.
    */
  def updateString(digest: MessageDigest, value: String): Unit = {
    digest.update(value.getBytes(StandardCharsets.UTF_8))
    digest.update(0.toByte)
  }

  private def updateBytes(digest: MessageDigest, bytes: Array[Byte]): Unit = {
    digest.update(bytes)
  }

  /** Hash the specified file's contents into `digest`, followed by a separator
    * byte.
    */
  def updateFile(digest: MessageDigest, path: Path): Unit = {
    updateBytes(digest, Files.readAllBytes(path))
    digest.update(0.toByte)
  }

  /** Hash the contents of regular files under `root`, optionally filtered by
    * their path relative to `root`. Files are visited in sorted order so the
    * digest is deterministic.
    */
  def updateFiles(
    digest:     MessageDigest,
    root:       Path,
    pathFilter: String => Boolean = _ => true
  ): Unit = {
    if (!Files.exists(root)) return
    val stream = Files.walk(root)
    try {
      val files = stream
        .iterator()
        .asScala
        .filter(Files.isRegularFile(_))
        .map(path => root.relativize(path).toString.replace('\\', '/') -> path)
        .toSeq
        .sortBy(_._1)
      files.foreach { case (relativePath, path) =>
        if (pathFilter(relativePath)) {
          updateString(digest, relativePath)
          updateFile(digest, path)
        }
      }
    } finally {
      stream.close()
    }
  }

  /** Return the SHA-256 hash of regular files under `root` as a lowercase hex
    * string.
    */
  def hashFiles(root: Path, pathFilter: String => Boolean = _ => true): String = {
    val digest = newDigest()
    updateFiles(digest, root, pathFilter)
    hex(digest)
  }

  /** Finalize `digest` and return its bytes as a lowercase hex string. */
  def hex(digest: MessageDigest): String = hex(digest.digest())

  private def hex(bytes: Array[Byte]): String = {
    val builder = new StringBuilder(bytes.length * 2)
    bytes.foreach { byte =>
      val value = byte & 0xff
      builder.append(HexDigits.charAt(value >>> 4))
      builder.append(HexDigits.charAt(value & 0x0f))
    }
    builder.toString()
  }
}

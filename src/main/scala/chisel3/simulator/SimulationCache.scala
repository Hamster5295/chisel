// SPDX-License-Identifier: Apache-2.0

package chisel3.simulator

import svsim.Workspace
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.security.MessageDigest
import scala.jdk.CollectionConverters._

/** Configuration for ChiselSim simulation caching.
  *
  * @param directory directory in which cached simulator builds are stored. If
  * `None`, the cache is stored in `build/chiselsim-cache` under the project
  * root.
  */
final case class CacheConfig(directory: Option[Path] = None) {

  /** The absolute, normalized cache directory. */
  def resolvedDirectory: Path = directory
    .map(path => if (path.isAbsolute) path else Workspace.getProjectRootOrCwd.resolve(path))
    .getOrElse(Workspace.getProjectRootOrCwd.resolve("build").resolve("chiselsim-cache"))
    .toAbsolutePath
    .normalize()
}

object CacheConfig {

  /** Default cache configuration. */
  val default: CacheConfig = CacheConfig()
}

private[simulator] object CacheHashing {

  private val HexDigits = "0123456789abcdef"

  def newDigest(): MessageDigest = MessageDigest.getInstance("SHA-256")

  def updateString(digest: MessageDigest, value: String): Unit = {
    digest.update(value.getBytes(StandardCharsets.UTF_8))
    digest.update(0.toByte)
  }

  def updateBytes(digest: MessageDigest, bytes: Array[Byte]): Unit = {
    digest.update(bytes)
  }

  def hex(digest: MessageDigest): String = {
    val bytes = digest.digest()
    val builder = new StringBuilder(bytes.length * 2)
    bytes.foreach { byte =>
      val value = byte & 0xff
      builder.append(HexDigits.charAt(value >>> 4))
      builder.append(HexDigits.charAt(value & 0x0f))
    }
    builder.toString()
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
          updateBytes(digest, Files.readAllBytes(path))
        }
      }
    } finally {
      stream.close()
    }
  }

  /** Hash all `.fir` files under a workspace's support-artifacts directory.
    * This is the FIRRTL emitted by Chisel before it is lowered to
    * SystemVerilog.
    */
  def hashFirrtlFiles(supportArtifactsPath: String): String = {
    val digest = newDigest()
    updateFiles(digest, java.nio.file.Paths.get(supportArtifactsPath), _.endsWith(".fir"))
    hex(digest)
  }
}

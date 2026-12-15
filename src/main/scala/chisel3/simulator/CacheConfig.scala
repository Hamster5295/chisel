// SPDX-License-Identifier: Apache-2.0

package chisel3.simulator

import java.nio.file.Path

import svsim.Workspace

/** Configuration for ChiselSim simulation caching.
  *
  * @param directory the directory in which cached simulator builds are stored.
  * If `None`, the cache is stored in `build/chiselsim-cache` under the project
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

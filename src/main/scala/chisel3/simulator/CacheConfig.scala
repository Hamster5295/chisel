// SPDX-License-Identifier: Apache-2.0

package chisel3.simulator

import java.nio.file.{Path, Paths}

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

  /** The directory containing shared compiled simulator artifacts. */
  def simulatorDirectory: Path = resolvedDirectory.resolve("simulator")

  /** The root directory containing per-test cached simulation workspaces. */
  def workdirDirectory: Path = resolvedDirectory.resolve("workdir")

  /** Map a ChiselSim testing directory into the cached workdir tree.
    *
    * Paths under `build/chiselsim` are mapped relative to that directory. Other
    * paths under the project root preserve their project-relative structure.
    * Paths outside the project root are mapped under `workdir/ephemeral`.
    */
  def workdirDirectoryFor(testingDirectory: Path): Path = {
    val normalized = testingDirectory.toAbsolutePath.normalize()
    if (normalized.startsWith(workdirDirectory)) {
      normalized
    } else {
      val projectRoot = Workspace.getProjectRootOrCwd.toAbsolutePath.normalize()
      val defaultTestingDirectory = projectRoot.resolve("build").resolve("chiselsim")
      val relative =
        if (normalized.startsWith(defaultTestingDirectory)) {
          defaultTestingDirectory.relativize(normalized)
        } else if (normalized.startsWith(projectRoot)) {
          projectRoot.relativize(normalized)
        } else {
          val name = Option(normalized.getFileName).map(_.toString).getOrElse("root")
          Paths.get("ephemeral").resolve(name)
        }
      workdirDirectory.resolve(relative)
    }
  }
}

object CacheConfig {

  /** Default cache configuration. */
  val default: CacheConfig = CacheConfig()
}

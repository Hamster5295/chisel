// SPDX-License-Identifier: Apache-2.0

package chiselTests.simulator

import chisel3._
import chisel3.simulator.{CacheConfig, Exceptions, FailedExpectationException, Settings}
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.funspec.AnyFunSpec
import org.scalatest.matchers.should.Matchers

import java.nio.file.{Files, Path}
import java.nio.file.attribute.FileTime
import java.util.concurrent.{Callable, Executors, TimeUnit}
import scala.jdk.CollectionConverters._
import svsim.PlusArg

class SimulationCacheSpec extends AnyFunSpec with Matchers with ChiselSim {

  private def deleteRecursively(path: Path): Unit = {
    if (Files.exists(path)) {
      val stream = Files.walk(path)
      try stream.iterator.asScala.toSeq.reverse.foreach(Files.deleteIfExists)
      finally stream.close()
    }
  }

  private def withTempCache(test: Path => Unit): Unit = {
    val dir = Files.createTempDirectory("chiselsim-cache-spec-")
    try test(dir)
    finally deleteRecursively(dir)
  }

  private def cachedBuilds(cacheDir: Path): Seq[Path] = {
    val versionDir = cacheDir.resolve("v1")
    if (!Files.isDirectory(versionDir)) {
      Seq.empty
    } else {
      val stream = Files.list(versionDir)
      try stream.iterator.asScala.filter(Files.isDirectory(_)).toSeq
      finally stream.close()
    }
  }

  private def simulationBinary(cacheDir: Path): Path = {
    val entry = cachedBuilds(cacheDir).head
    entry.resolve("workdir-verilator").resolve("simulation")
  }

  class Passthrough extends Module {
    val io = IO(new Bundle {
      val in = Input(UInt(8.W))
      val out = Output(UInt(8.W))
    })
    io.out := RegNext(io.in, 0.U)
  }

  class OtherModule extends Module {
    val io = IO(new Bundle {
      val in = Input(UInt(8.W))
      val out = Output(UInt(8.W))
    })
    io.out := io.in + 1.U
  }

  class RawPassthrough extends RawModule {
    val in = IO(Input(UInt(8.W)))
    val out = IO(Output(UInt(8.W)))
    out := in
  }

  class AssertingModule extends Module {
    val io = IO(new Bundle {
      val in = Input(Bool())
    })
    chisel3.assert(io.in, "cached assertion failure")
  }

  describe("simulateCached") {
    it("defaults to build/chiselsim-cache in the project") {
      CacheConfig.default.resolvedDirectory shouldBe
        svsim.Workspace.getProjectRootOrCwd.resolve("build").resolve("chiselsim-cache").toAbsolutePath.normalize()
    }

    it("runs and reuses a cached Verilator build") {
      withTempCache { cacheDir =>
        val cache = CacheConfig(directory = Some(cacheDir))

        def run(subdir: String): Unit = {
          simulateCached(new Passthrough, cache = cache, subdirectory = Some(subdir)) { dut =>
            dut.io.in.poke(42.U)
            dut.clock.step()
            dut.io.out.expect(42.U)
          }
        }

        run("first")
        val builds = cachedBuilds(cacheDir)
        builds should have size 1
        val binary = simulationBinary(cacheDir)
        Files.isRegularFile(binary) shouldBe true

        // Ensure the second call reuses the existing binary. If it recompiled,
        // the cache entry would be replaced and the timestamp would change.
        val oldTime = FileTime.fromMillis(1000000000000L)
        Files.setLastModifiedTime(binary, oldTime)

        run("second")

        cachedBuilds(cacheDir) should have size 1
        Files.getLastModifiedTime(binary) shouldBe oldTime
      }
    }

    it("creates distinct cache entries for distinct modules") {
      withTempCache { cacheDir =>
        val cache = CacheConfig(directory = Some(cacheDir))

        simulateCached(new Passthrough, cache = cache) { dut =>
          dut.io.in.poke(1.U)
          dut.clock.step()
          dut.io.out.expect(1.U)
        }
        cachedBuilds(cacheDir) should have size 1

        simulateCached(new OtherModule, cache = cache) { dut =>
          dut.io.in.poke(1.U)
          dut.io.out.expect(2.U)
        }
        cachedBuilds(cacheDir) should have size 2
      }
    }

    it("records a FIRRTL hash in the cache manifest") {
      withTempCache { cacheDir =>
        val cache = CacheConfig(directory = Some(cacheDir))
        simulateCached(new Passthrough, cache = cache) { dut =>
          dut.io.in.poke(0.U)
          dut.clock.step()
          dut.io.out.expect(0.U)
        }

        val manifest = cachedBuilds(cacheDir).head.resolve("manifest.properties")
        val properties = new java.util.Properties()
        val input = Files.newInputStream(manifest)
        try properties.load(input)
        finally input.close()
        properties.getProperty("cacheKeyContext") should include("firHash=")
        properties.getProperty("cacheKeyContext") should not include "firHash=\n"
      }
    }

    it("still reports simulation failures from a cached build") {
      withTempCache { cacheDir =>
        val cache = CacheConfig(directory = Some(cacheDir))
        intercept[FailedExpectationException[_]] {
          simulateCached(new Passthrough, cache = cache) { dut =>
            dut.io.in.poke(42.U)
            dut.clock.step()
            dut.io.out.expect(43.U)
          }
        }
      }
    }

    it("reads assertion logs from cached builds") {
      withTempCache { cacheDir =>
        val cache = CacheConfig(directory = Some(cacheDir))
        def run(): Unit = simulateCached(new AssertingModule, cache = cache) { dut =>
          dut.io.in.poke(false.B)
          dut.clock.step(2)
        }
        intercept[Exceptions.AssertionFailed] {
          run()
        }
        cachedBuilds(cacheDir) should have size 1
        intercept[Exceptions.AssertionFailed] {
          run()
        }
        cachedBuilds(cacheDir) should have size 1
      }
    }

    it("reuses a build when only runtime plusargs differ") {
      withTempCache { cacheDir =>
        val cache = CacheConfig(directory = Some(cacheDir))
        simulateCached(new Passthrough, cache = cache) { dut =>
          dut.io.in.poke(1.U)
          dut.clock.step()
          dut.io.out.expect(1.U)
        }

        val settings = Settings.default[Passthrough].copy(plusArgs = Seq(new PlusArg("foo")))
        simulateCached(new Passthrough, settings = settings, cache = cache) { dut =>
          dut.io.in.poke(2.U)
          dut.clock.step()
          dut.io.out.expect(2.U)
        }
        cachedBuilds(cacheDir) should have size 1
      }
    }

    it("creates a new entry when firtool options change") {
      withTempCache { cacheDir =>
        val cache = CacheConfig(directory = Some(cacheDir))
        simulateCached(new Passthrough, cache = cache) { dut =>
          dut.io.in.poke(1.U)
          dut.clock.step()
          dut.io.out.expect(1.U)
        }
        cachedBuilds(cacheDir) should have size 1

        simulateCached(new Passthrough, firtoolOpts = Array("--strip-debug-info"), cache = cache) { dut =>
          dut.io.in.poke(2.U)
          dut.clock.step()
          dut.io.out.expect(2.U)
        }
        cachedBuilds(cacheDir) should have size 2
      }
    }

    it("works through EphemeralSimulator") {
      withTempCache { cacheDir =>
        val cache = CacheConfig(directory = Some(cacheDir))
        chisel3.simulator.EphemeralSimulator.simulateCached(new RawPassthrough, cache = cache) { dut =>
          dut.in.poke(9.U)
          dut.out.expect(9.U)
        }
        cachedBuilds(cacheDir) should have size 1
      }
    }

    it("deduplicates concurrent compilations of the same module") {
      withTempCache { cacheDir =>
        val cache = CacheConfig(directory = Some(cacheDir))
        val executor = Executors.newFixedThreadPool(2)
        try {
          val tasks = Seq("a", "b").map { subdir =>
            new Callable[Unit] {
              override def call(): Unit =
                simulateCached(new Passthrough, cache = cache, subdirectory = Some(subdir)) { dut =>
                  dut.io.in.poke(7.U)
                  dut.clock.step()
                  dut.io.out.expect(7.U)
                }
            }
          }
          val futures = tasks.map(task => executor.submit(task))
          futures.foreach(_.get(120, TimeUnit.SECONDS))
        } finally {
          executor.shutdownNow()
        }
        cachedBuilds(cacheDir) should have size 1
      }
    }
  }
}

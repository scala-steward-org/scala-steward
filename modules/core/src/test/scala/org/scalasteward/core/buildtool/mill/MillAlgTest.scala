/*
 * Copyright 2018-2025 Scala Steward contributors
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package org.scalasteward.core.buildtool.mill

import cats.effect.unsafe.implicits.global
import munit.FunSuite
import org.scalasteward.core.BuildInfo
import org.scalasteward.core.TestSyntax.*
import org.scalasteward.core.buildtool.BuildRoot
import org.scalasteward.core.buildtool.mill.MillAlg.extractDeps
import org.scalasteward.core.data.{Repo, Version}
import org.scalasteward.core.mock.MockContext.context.*
import org.scalasteward.core.mock.MockState.TraceEntry.Cmd
import org.scalasteward.core.mock.{MockEffOps, MockState}

class MillAlgTest extends FunSuite {
  test("getDependencies, version < 0.11") {
    val repo = Repo("lihaoyi", "fastparse")
    val buildRoot = BuildRoot(repo, ".")
    val buildRootDir = workspaceAlg.buildRootDir(buildRoot).unsafeRunSync()
    val predef = s"$buildRootDir/scala-steward.sc"
    val millCmd = Cmd.execSandboxed(buildRootDir, "mill", "-i", "-p", predef, "show", extractDeps)
    val initial = MockState.empty
      .copy(commandOutputs = Map(millCmd -> Right(List("""{"modules":[]}"""))))
      .addFiles(buildRootDir / ".mill-version" -> "0.10.0", buildRootDir / "build.sc" -> "")
      .unsafeRunSync()
    val state = millAlg.getDependencies(buildRoot).runS(initial).unsafeRunSync()
    val expected = initial.copy(
      trace = Vector(
        Cmd("read", s"$buildRootDir/build.mill"),
        Cmd("read", s"$buildRootDir/build.mill.scala"),
        Cmd("read", s"$buildRootDir/build.sc"),
        Cmd("read", s"$buildRootDir/.mill-version"),
        Cmd("write", predef),
        millCmd,
        Cmd("rm", "-rf", predef),
        Cmd("test", "-f", s"$buildRootDir/build.mill"),
        Cmd("test", "-f", s"$buildRootDir/build.mill.scala"),
        Cmd("test", "-f", s"$buildRootDir/build.sc"),
        Cmd("read", s"$buildRootDir/build.sc")
      )
    )
    assertEquals(state, expected)
  }

  test("getDependencies, no version pinned") {
    val repo = Repo("mill-alg", "test-no-version")
    val buildRoot = BuildRoot(repo, ".")
    val buildRootDir = workspaceAlg.buildRootDir(buildRoot).unsafeRunSync()
    val millCmd = Cmd.execSandboxed(
      buildRootDir,
      "mill",
      "--no-server",
      "--ticker",
      "false",
      "--import",
      s"ivy:org.scala-steward::${BuildInfo.millPluginArtifactName}::${BuildInfo.millPluginVersion}",
      "show",
      extractDeps
    )
    val initial = MockState.empty
      .copy(commandOutputs = Map(millCmd -> Right(List("""{"modules":[]}"""))))
      .addFiles(buildRootDir / "build.mill" -> "package build")
      .unsafeRunSync()
    val state = millAlg.getDependencies(buildRoot).runS(initial).unsafeRunSync()
    val expected = initial.copy(
      trace = Vector(
        Cmd("read", s"$buildRootDir/build.mill"),
        Cmd("read", s"$buildRootDir/build.mill.scala"),
        Cmd("read", s"$buildRootDir/build.sc"),
        Cmd("read", s"$buildRootDir/.mill-version"),
        Cmd("read", s"$buildRootDir/.config/mill-version"),
        millCmd
      )
    )
    assertEquals(state, expected)
  }

  test("getDependencies, 0.11 <= version < 0.12") {
    val repo = Repo("lihaoyi", "fastparse")
    val buildRoot = BuildRoot(repo, ".")
    val buildRootDir = workspaceAlg.buildRootDir(buildRoot).unsafeRunSync()
    val millCmd = Cmd.execSandboxed(
      buildRootDir,
      "mill",
      "--no-server",
      "--disable-ticker",
      "--import",
      s"ivy:org.scala-steward::${BuildInfo.millPluginArtifactName}::${BuildInfo.millPluginVersion}",
      "show",
      extractDeps
    )
    val initial = MockState.empty
      .copy(commandOutputs = Map(millCmd -> Right(List("""{"modules":[]}"""))))
      .addFiles(buildRootDir / ".mill-version" -> "0.11.0", buildRootDir / "build.sc" -> "")
      .unsafeRunSync()
    val state = millAlg.getDependencies(buildRoot).runS(initial).unsafeRunSync()
    val expected = initial.copy(
      trace = Vector(
        Cmd("read", s"$buildRootDir/build.mill"),
        Cmd("read", s"$buildRootDir/build.mill.scala"),
        Cmd("read", s"$buildRootDir/build.sc"),
        Cmd("read", s"$buildRootDir/.mill-version"),
        millCmd,
        Cmd("test", "-f", s"$buildRootDir/build.mill"),
        Cmd("test", "-f", s"$buildRootDir/build.mill.scala"),
        Cmd("test", "-f", s"$buildRootDir/build.sc"),
        Cmd("read", s"$buildRootDir/build.sc")
      )
    )
    assertEquals(state, expected)
  }

  test("getDependencies, 0.12 <= version") {
    val repo = Repo("mill-alg", "test-3")
    val buildRoot = BuildRoot(repo, ".")
    val buildRootDir = workspaceAlg.buildRootDir(buildRoot).unsafeRunSync()
    val millCmd = Cmd.execSandboxed(
      buildRootDir,
      "mill",
      "--no-server",
      "--ticker",
      "false",
      "--import",
      s"ivy:org.scala-steward::${BuildInfo.millPluginArtifactName}::${BuildInfo.millPluginVersion}",
      "show",
      extractDeps
    )
    val initial = MockState.empty
      .copy(commandOutputs = Map(millCmd -> Right(List("""{"modules":[]}"""))))
      .addFiles(buildRootDir / ".mill-version" -> "0.12.5", buildRootDir / "build.sc" -> "")
      .unsafeRunSync()
    val state = millAlg.getDependencies(buildRoot).runS(initial).unsafeRunSync()
    val expected = initial.copy(
      trace = Vector(
        Cmd("read", s"$buildRootDir/build.mill"),
        Cmd("read", s"$buildRootDir/build.mill.scala"),
        Cmd("read", s"$buildRootDir/build.sc"),
        Cmd("read", s"$buildRootDir/.mill-version"),
        millCmd,
        Cmd("test", "-f", s"$buildRootDir/build.mill"),
        Cmd("test", "-f", s"$buildRootDir/build.mill.scala"),
        Cmd("test", "-f", s"$buildRootDir/build.sc"),
        Cmd("read", s"$buildRootDir/build.sc")
      )
    )
    assertEquals(state, expected)
  }

  test("getDependencies, 1 <= version") {
    val repo = Repo("mill-alg", "test-3")
    val buildRoot = BuildRoot(repo, ".")
    val buildRootDir = workspaceAlg.buildRootDir(buildRoot).unsafeRunSync()
    val millCmd = Cmd.execSandboxed(
      buildRootDir,
      "mill",
      "--no-server",
      "--ticker",
      "false",
      "--import",
      s"ivy:org.scala-steward::${BuildInfo.millPluginArtifactName}::${BuildInfo.millPluginVersion}",
      "show",
      extractDeps
    )
    val initial = MockState.empty
      .copy(commandOutputs = Map(millCmd -> Right(List("""{"modules":[]}"""))))
      .addFiles(buildRootDir / "build.mill" -> "//| mill-version: 1.0.6")
      .unsafeRunSync()
    val state = millAlg.getDependencies(buildRoot).runS(initial).unsafeRunSync()
    val expected = initial.copy(
      trace = Vector(
        Cmd("read", s"$buildRootDir/build.mill"),
        millCmd,
        Cmd("test", "-f", s"$buildRootDir/build.mill"),
        Cmd("read", s"$buildRootDir/build.mill")
      )
    )
    assertEquals(state, expected)
  }

  test("getDependencies, 1 <= version: Mill itself is looked up as mill-dist") {
    val repo = Repo("mill-alg", "test-4")
    val buildRoot = BuildRoot(repo, ".")
    val buildRootDir = workspaceAlg.buildRootDir(buildRoot).unsafeRunSync()
    val millCmd = Cmd.execSandboxed(
      buildRootDir,
      "mill",
      "--no-server",
      "--ticker",
      "false",
      "--import",
      s"ivy:org.scala-steward::${BuildInfo.millPluginArtifactName}::${BuildInfo.millPluginVersion}",
      "show",
      extractDeps
    )
    val initial = MockState.empty
      .copy(commandOutputs = Map(millCmd -> Right(List("""{"modules":[]}"""))))
      .addFiles(buildRootDir / ".mill-version" -> "1.1.7", buildRootDir / "build.mill" -> "")
      .unsafeRunSync()
    val deps = millAlg.getDependencies(buildRoot).runA(initial).unsafeRunSync()
    assert(deps.flatMap(_.value).contains("com.lihaoyi".g % "mill-dist".a % "1.1.7"))
  }

  test("millMainArtifact") {
    assertEquals(MillAlg.millMainArtifact(Version("0.12.17")).artifactId.name, "mill-main")
    assertEquals(MillAlg.millMainArtifact(Version("1.0.0-M1")).artifactId.name, "mill-dist")
    assertEquals(MillAlg.millMainArtifact(Version("1.1.7")).artifactId.name, "mill-dist")
  }

  test("isMillMainUpdate") {
    assert(
      MillAlg.isMillMainUpdate(("com.lihaoyi".g % "mill-main".a % "0.12.5" %> "0.12.17").single)
    )
    assert(MillAlg.isMillMainUpdate(("com.lihaoyi".g % "mill-dist".a % "1.1.7" %> "1.3.1").single))
    assert(!MillAlg.isMillMainUpdate(("com.lihaoyi".g % "mill-libs".a % "1.1.7" %> "1.3.1").single))
  }

  test("predef-content") {
    assert(MillAlg.content(None).contains("_mill$MILL_BIN_PLATFORM"))
    assert(MillAlg.content(Some(Version("0.6.1"))).contains("_mill0.6"))
    assert(MillAlg.content(Some(Version("0.7.0"))).contains("_mill0.7"))
    assert(MillAlg.content(Some(Version("0.8.0"))).contains("_mill0.7"))
    assert(MillAlg.content(Some(Version("0.9.14"))).contains("_mill0.9"))
    assert(MillAlg.content(Some(Version("0.10.0"))).contains("_mill$MILL_BIN_PLATFORM"))
  }
}

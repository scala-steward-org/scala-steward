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

package org.scalasteward.core.update

import cats.effect.unsafe.implicits.global
import cats.syntax.all.*
import io.circe.Json
import io.circe.literal.*
import munit.FunSuite
import org.http4s.circe.*
import org.http4s.dsl.Http4sDsl
import org.http4s.{HttpApp, Response}
import org.scalasteward.core.TestSyntax.*
import org.scalasteward.core.coursier.VersionsCache.VersionWithFirstSeen
import org.scalasteward.core.data.{
  ArtifactForUpdate,
  ArtifactUpdateCandidates,
  CrossDependency,
  GroupId,
  Resolver,
  SemVer,
  Version
}
import org.scalasteward.core.mock.MockContext.context.filterAlg
import org.scalasteward.core.mock.MockState.TraceEntry.Log
import org.scalasteward.core.mock.{MockConfig, MockContext, MockEff, MockEffOps, MockState}
import org.scalasteward.core.repoconfig.*
import org.scalasteward.core.update.FilterAlg.*
import org.scalasteward.core.util.{Nel, Timestamp}
import org.scalasteward.core.vulnerability.ClearOsvCache

import scala.concurrent.duration.DurationInt

class FilterAlgTest extends FunSuite with Http4sDsl[MockEff] with ClearOsvCache {
  private val config = RepoConfig.empty
  private val resolvers = List(Resolver.mavenCentral)
  val currentTime = Timestamp(0)

  // 3.15 is a made-up LTS series that no version prefix check knows.
  private val scalaVersionLine: Version => Option[ScalaVersionLine] = version =>
    Map(
      "3.3" -> ScalaVersionLine.Lts,
      "3.4" -> ScalaVersionLine.Next,
      "3.7" -> ScalaVersionLine.Next,
      "3.8" -> ScalaVersionLine.Next,
      "3.9" -> ScalaVersionLine.Lts,
      "3.10" -> ScalaVersionLine.Next,
      "3.15" -> ScalaVersionLine.Lts
    ).get(version.value.split('.').take(2).mkString("."))

  test("localFilter: SNAP -> SNAP") {
    val update =
      ("org.scalatest".g % "scalatest".a % "3.0.8-SNAP2" %> Nel.of("3.0.8-SNAP10")).single
    assertEquals(
      localFilter(update, config, currentTime, cooldownExempt = None),
      Right(update.asSoleUpdate)
    )
  }

  test("localFilter: RC -> SNAP") {
    val update = ("org.scalatest".g % "scalatest".a % "3.0.8-RC2" %> Nel.of("3.1.0-SNAP10")).single
    assertEquals(
      localFilter(update, config, currentTime, cooldownExempt = None),
      Left(NoSuitableNextVersion(update))
    )
  }

  test("localFilter: update without bad version") {
    val update = ("com.jsuereth".g % "sbt-pgp".a % "1.1.0" %> Nel.of("1.1.2", "2.0.0")).single
    assertEquals(
      localFilter(update, config, currentTime, cooldownExempt = None),
      Right(update.asSpecificUpdate("1.1.2".v))
    )
  }

  test("localFilter: Scala 2.13 is not updated to Scala 3 when a newer 2.13 pre-release exists") {
    val update =
      ("org.scala-lang".g % ("scala-library", "scala-library_2.13").a % "2.13.18" %> Nel.of(
        "2.13.19-M1",
        "3.10.0"
      )).single
    assert(clue(localFilter(update, config, currentTime, cooldownExempt = None)).isLeft)
  }

  test("localFilter: Scala 2.13 is updated to a newer 2.13 release, not to Scala 3") {
    val update =
      ("org.scala-lang".g % ("scala-library", "scala-library_2.13").a % "2.13.18" %> Nel.of(
        "2.13.19",
        "3.10.0"
      )).single
    assertEquals(
      localFilter(update, config, currentTime, cooldownExempt = None).map(_.nextVersion),
      Right("2.13.19".v)
    )
  }

  test("localFilter: update with bad version") {
    val update = ("com.jsuereth".g % "sbt-pgp".a % "1.1.2-1" %> Nel.of("1.1.2", "2.0.0")).single
    assertEquals(
      localFilter(update, config, currentTime, cooldownExempt = None),
      Right(update.asSpecificUpdate("2.0.0".v))
    )
  }

  test("localFilter: update with bad version 2") {
    val update = ("net.sourceforge.plantuml".g % "plantuml".a % "1.2019.11" %>
      Nel.of("7726", "8020", "2017.09", "1.2019.12")).single
    assertEquals(
      localFilter(update, config, currentTime, cooldownExempt = None),
      Right(update.asSpecificUpdate("1.2019.12".v))
    )
  }

  test("localFilter: update to pre-releases of a different series") {
    val update = ("com.jsuereth".g % "sbt-pgp".a % "1.1.2-1" %> Nel.of("2.0.1-M3")).single
    assertEquals(
      localFilter(update, config, currentTime, cooldownExempt = None),
      Left(NoSuitableNextVersion(update))
    )
  }

  test("localFilter: allowed update to pre-releases of a different series") {
    val update = ("com.jsuereth".g % "sbt-pgp".a % "1.1.2-1" %> Nel.of("2.0.1-M3")).single
    val allowedPreReleases = UpdatePattern("com.jsuereth".g, Some("sbt-pgp"), None) ::
      config.updatesOrDefault.allowPreReleasesOrDefault
    val configWithAllowed = config.copy(updates =
      config.updatesOrDefault.copy(allowPreReleases = allowedPreReleases.some).some
    )

    val expected = Right(update.asSpecificUpdate("2.0.1-M3".v))
    assertEquals(
      localFilter(update, configWithAllowed, currentTime, cooldownExempt = None),
      expected
    )
  }

  test("localFilter: update to the latest version via config updates.alwaysLatest") {
    val update = ("io.example".g % "foo".a % "0.0.98" %> Nel.of("0.0.99", "0.1.0")).single
    val configWithAlwaysLatest = RepoConfig(updates =
      UpdatesConfig(alwaysLatest = List(UpdatePattern("io.example".g, None, None)).some).some
    )

    assertEquals(
      localFilter(update, config, currentTime, cooldownExempt = None),
      Right(update.asSpecificUpdate("0.0.99".v))
    )
    assertEquals(
      localFilter(update, configWithAlwaysLatest, currentTime, cooldownExempt = None),
      Right(update.asSpecificUpdate("0.1.0".v))
    )
  }

  test("ignore update via config updates.ignore") {
    val config = RepoConfig(updates =
      UpdatesConfig(ignore =
        List(
          UpdatePattern(
            GroupId("eu.timepit"),
            Some("refined"),
            Some(VersionPattern(prefix = Some("0.8.")))
          )
        ).some
      ).some
    )

    // ignore update to any version starting with 0.8.*
    val update1 = ("eu.timepit".g % "refined".a % "0.8.0" %> Nel.of("0.8.1")).single
    val initialState1 = MockState.empty
    val (state1, filtered1) =
      filterAlg.localFilterSingle(config, update1, resolvers).runSA(initialState1).unsafeRunSync()

    assertEquals(filtered1, None)
    val expected1 = initialState1.copy(
      trace = Vector(Log("Ignore eu.timepit:refined : 0.8.0 -> 0.8.1 (reason: ignored by config)"))
    )
    assertEquals(state1, expected1)

    // but at the same time allows update on greater (and smaller) versions
    val update2 = ("eu.timepit".g % "refined".a % "0.9.0" %> Nel.of("0.9.1")).single
    val initialState2 = MockState.empty
    val (state2, filtered2) =
      filterAlg.localFilterSingle(config, update2, resolvers).runSA(initialState2).unsafeRunSync()

    assertEquals(filtered2, Some(update2.asSpecificUpdate("0.9.1".v)))
    assertEquals(state2, initialState2)
  }

  test("ignored versions are removed") {
    val update =
      ("org.scala-lang".g % "scala-compiler".a % "2.13.6" %> Nel.of("2.13.7", "2.13.8")).single
    val config = RepoConfig(updates =
      UpdatesConfig(ignore =
        List(
          UpdatePattern(
            GroupId("org.scala-lang"),
            Some("scala-compiler"),
            Some(VersionPattern(exact = Some("2.13.8")))
          )
        ).some
      ).some
    )
    val expected = Right(update.asSpecificUpdate("2.13.7".v))
    assertEquals(localFilter(update, config, currentTime, cooldownExempt = None), expected)
  }

  test("ignore update via config updates.pin") {
    val update1 = ("org.http4s".g % "http4s-dsl".a % "0.17.0" %> Nel.of("0.18.0")).single
    val update2 = ("eu.timepit".g % "refined".a % "0.8.0" %> Nel.of("0.8.1")).single
    val update3 = ("eu.timepit".g % "refined".a % "0.9.0" %> Nel.of("0.9.1")).single

    val config = RepoConfig(
      updates = UpdatesConfig(
        pin = List(
          UpdatePattern(
            update1.artifactForUpdate.groupId,
            None,
            Some(VersionPattern(Some("0.17")))
          ),
          UpdatePattern(
            update2.artifactForUpdate.groupId,
            Some("refined"),
            Some(VersionPattern(Some("0.8")))
          )
        ).some
      ).some
    )

    val filtered1 = filterAlg
      .localFilterSingle(config, update1, resolvers)
      .runA(MockState.empty)
      .unsafeRunSync()

    assertEquals(filtered1, None)

    val filtered2 = filterAlg
      .localFilterSingle(config, update2, resolvers)
      .runA(MockState.empty)
      .unsafeRunSync()

    assertEquals(filtered2, Some(update2.asSpecificUpdate("0.8.1".v)))

    // pinning the version to 0.8, prevents updates to greater versions, too.
    // becasue the artifact is "pinned" to version with the "0.8." prefix
    val filtered3 = filterAlg
      .localFilterSingle(config, update3, resolvers)
      .runA(MockState.empty)
      .unsafeRunSync()

    assertEquals(filtered3, None)
  }

  test("ignore update via config updates.allow") {
    val included = List(
      ("org.my1".g % "artifact".a % "0.8.0" %> Nel.of("0.8.1")).single,
      ("org.my2".g % "artifact".a % "0.8.0" %> Nel.of("0.8.1")).single,
      ("org.my2".g % "artifact".a % "0.8.0" %> Nel.of("0.9.1")).single
    )
    val notIncluded = List(
      ("org.http4s".g % "http4s-dsl".a % "0.17.0" %> Nel.of("0.18.0")).single,
      ("org.my1".g % "artifact".a % "0.8.0" %> Nel.of("0.9.1")).single,
      ("org.my3".g % "abc".a % "0.8.0" %> Nel.of("0.8.1")).single
    )

    val config = RepoConfig(
      updates = UpdatesConfig(
        allow = List(
          UpdatePattern(GroupId("org.my1"), None, Some(VersionPattern(Some("0.8")))),
          UpdatePattern(GroupId("org.my2"), None, None),
          UpdatePattern(GroupId("org.my3"), Some("artifact"), None)
        ).some
      ).some
    )

    included.foreach { update =>
      val filtered = filterAlg
        .localFilterSingle(config, update, resolvers)
        .runA(MockState.empty)
        .unsafeRunSync()

      assertEquals(filtered, Some(update.asSoleUpdate))
    }
    notIncluded.foreach { update =>
      val filtered = filterAlg
        .localFilterSingle(config, update, resolvers)
        .runA(MockState.empty)
        .unsafeRunSync()

      assertEquals(filtered, None)
    }
  }

  test("ignore update via config updates.pin using suffix") {
    val update = ("com.microsoft.sqlserver".g % "mssql-jdbc".a % "7.2.2.jre8" %>
      Nel.of("7.2.2.jre11", "7.3.0.jre8", "7.3.0.jre11")).single

    val config = RepoConfig(
      updates = UpdatesConfig(
        pin = List(
          UpdatePattern(
            update.artifactForUpdate.groupId,
            Some(update.artifactForUpdate.artifactId.name),
            Some(VersionPattern(suffix = Some("jre8")))
          )
        ).some
      ).some
    )

    val filtered = localFilter(update, config, currentTime, cooldownExempt = None)
    assertEquals(filtered, Right(update.asSpecificUpdate("7.3.0.jre8".v)))
  }

  test("ignore update via config updates.ignore using suffix") {
    val update = ("com.microsoft.sqlserver".g % "mssql-jdbc".a % "7.2.2.jre8" %>
      Nel.of("7.2.2.jre11", "7.3.0.jre8", "7.3.0.jre11")).single

    val config = RepoConfig(
      updates = UpdatesConfig(
        ignore = List(
          UpdatePattern(
            update.artifactForUpdate.groupId,
            Some(update.artifactForUpdate.artifactId.name),
            Some(VersionPattern(suffix = Some("jre11")))
          )
        ).some
      ).some
    )

    val filtered = localFilter(update, config, currentTime, cooldownExempt = None)
    assertEquals(filtered, Right(update.asSpecificUpdate("7.3.0.jre8".v)))
  }

  test("ignore update via config updates.pin using prefix and suffix") {
    val update = ("com.microsoft.sqlserver".g % "mssql-jdbc".a % "7.2.2.jre8" %>
      Nel.of("7.2.2.jre11", "7.3.0.jre8", "7.3.0.jre11")).single
    val artifactForUpdate = update.artifactForUpdate

    val config = RepoConfig(
      updates = UpdatesConfig(
        pin = List(
          UpdatePattern(
            artifactForUpdate.groupId,
            Some(artifactForUpdate.artifactId.name),
            Some(VersionPattern(Some("7.2."), Some("jre8")))
          )
        ).some
      ).some
    )

    assertEquals(
      localFilter(update, config, currentTime, cooldownExempt = None),
      Left(VersionPinnedByConfig(update))
    )
  }

  test("ignore version with 'contains' matcher") {
    val update =
      ("sqlserver".g % "mssql-jdbc".a % "7.2.2" %> Nel.of("7.3.0.feature.1", "7.3.0")).single
    val repoConfig = RepoConfigAlg.parseRepoConfig(
      """updates.ignore = [ { groupId = "sqlserver", version = { contains = "feature" } } ]"""
    )
    val obtained =
      repoConfig.flatMap(
        localFilter(update, _, currentTime, cooldownExempt = None).leftMap(_.show)
      )
    assertEquals(obtained.map(_.nextVersion), Right("7.3.0".v))
  }

  test("isDependencyConfigurationIgnored: false") {
    val dependency = "org.typelevel".g % ("cats-effect", "cats-effect_2.12").a % "1.0.0"
    assert(!isDependencyConfigurationIgnored(dependency.copy(configurations = Some("foo"))))
  }

  test("isDependencyConfigurationIgnored: true") {
    val dependency = "org.typelevel".g % ("cats-effect", "cats-effect_2.12").a % "1.0.0"
    assert(isDependencyConfigurationIgnored(dependency.copy(configurations = Some("scalafmt"))))
  }

  test("scalaLTSFilter: LTS->Next, no update") {
    val update1 = ("org.scala-lang".g % "scala3-compiler".a % "3.3.2" %> Nel.of("3.4.0")).single
    assertEquals(scalaLTSFilter(update1, scalaVersionLine), Left(IgnoreScalaNext(update1)))

    val update2 = ("org.scala-lang".g % "scala3-compiler".a % "3.9.2" %> Nel.of("3.10.0")).single
    assertEquals(scalaLTSFilter(update2, scalaVersionLine), Left(IgnoreScalaNext(update2)))

    val update3 = ("org.scala-lang".g % "scala3-compiler_3".a % "3.3.9" %> Nel.of("3.10.1")).single
    assertEquals(scalaLTSFilter(update3, scalaVersionLine), Left(IgnoreScalaNext(update3)))
  }

  test("scalaLTSFilter: LTS->LTS, filter versions") {
    val update =
      ("org.scala-lang".g % ("scala3-compiler", "scala3-compiler_3").a % "3.3.2" %> Nel.of(
        "3.3.3",
        "3.4.0",
        "3.9.0"
      )).single
    assertEquals(
      scalaLTSFilter(update, scalaVersionLine),
      Right(update.copy(newerVersionsWithFirstSeen = Nel.of("3.3.3", "3.9.0").map(_.vfs)))
    )
  }

  test("scalaLTSFilter: LTS->LTS for a series without a version prefix check") {
    val update =
      ("org.scala-lang".g % ("scala3-compiler", "scala3-compiler_3").a % "3.9.2" %> Nel.of(
        "3.10.0",
        "3.15.0"
      )).single
    assertEquals(
      scalaLTSFilter(update, scalaVersionLine),
      Right(update.copy(newerVersionsWithFirstSeen = Nel.of("3.15.0").map(_.vfs)))
    )
  }

  test("scalaLTSFilter: Next->Next") {
    val update =
      ("org.scala-lang".g % ("scala3-compiler", "scala3-compiler_3").a % "3.4.0" %> Nel.of(
        "3.4.1"
      )).single
    assertEquals(scalaLTSFilter(update, scalaVersionLine), Right(update))
  }

  test("scalaLTSFilter: Next->LTS") {
    val update =
      ("org.scala-lang".g % ("scala3-compiler", "scala3-compiler_3").a % "3.8.4" %> Nel.of(
        "3.9.0"
      )).single
    assertEquals(scalaLTSFilter(update, scalaVersionLine), Right(update))
  }

  test("scalaLTSFilter: unknown lines stay in the current series") {
    val update =
      ("org.scala-lang".g % ("scala3-compiler", "scala3-compiler_3").a % "3.8.3" %> Nel.of(
        "3.8.4",
        "3.9.0",
        "3.10.0"
      )).single
    assertEquals(
      scalaLTSFilter(update, unknownScalaVersionLine),
      Right(update.copy(newerVersionsWithFirstSeen = Nel.of("3.8.4").map(_.vfs)))
    )
  }

  test("scalaLTSFilter: LTS does not move to a series with an unknown line") {
    val update =
      ("org.scala-lang".g % ("scala3-compiler", "scala3-compiler_3").a % "3.9.0" %> Nel.of(
        "3.11.0"
      )).single
    assertEquals(scalaLTSFilter(update, scalaVersionLine), Left(IgnoreScalaNext(update)))
  }

  test("scalaLTSFilter: Scala after 3.8.x (the return of scala-library)") {
    val update37_38 =
      ("org.scala-lang".g % ("scala-library", "scala-library_3").a % "3.7.4" %> Nel.of(
        "3.8.1",
        "3.9.0"
      )).single
    assertEquals(scalaLTSFilter(update37_38, scalaVersionLine), Right(update37_38))

    val update213_38 =
      ("org.scala-lang".g % ("scala-library", "scala-library_2.13").a % "2.13.18" %> Nel.of(
        "3.8.1"
      )).single
    assertEquals(
      scalaLTSFilter(update213_38, scalaVersionLine),
      Left(NoSuitableNextVersion(update213_38))
    )

    val update213_39 =
      ("org.scala-lang".g % ("scala-library", "scala-library_2.13").a % "2.13.18" %> Nel.of(
        "3.9.0"
      )).single
    assertEquals(
      scalaLTSFilter(update213_39, scalaVersionLine),
      Left(NoSuitableNextVersion(update213_39))
    )
  }

  test("localFilterSingle: LTS->LTS with the version line from POMs") {
    val update =
      ("org.scala-lang".g % ("scala3-compiler", "scala3-compiler_3").a % "3.3.9" %> Nel.of(
        "3.9.0",
        "3.10.1"
      )).single
    val obtained = filterAlg
      .localFilterSingle(config, update, resolvers)
      .runA(MockContext.mockState)
      .unsafeRunSync()
    assertEquals(obtained, Some(update.asSpecificUpdate("3.9.0".v)))
  }

  test("localFilterSingle: LTS->LTS for an artifact declared with its Scala 3 suffix") {
    val update =
      ("org.scala-lang".g % "scala3-compiler_3".a % "3.3.9" %> Nel.of("3.9.0", "3.10.1")).single
    val obtained = filterAlg
      .localFilterSingle(config, update, resolvers)
      .runA(MockContext.mockState)
      .unsafeRunSync()
    assertEquals(obtained, Some(update.asSpecificUpdate("3.9.0".v)))
  }

  test("localFilterSingle: Next->Next with the version line from a pre-3.8 POM") {
    val update =
      ("org.scala-lang".g % ("scala3-compiler", "scala3-compiler_3").a % "3.7.4" %> Nel.of(
        "3.8.4"
      )).single
    val obtained = filterAlg
      .localFilterSingle(config, update, resolvers)
      .runA(MockContext.mockState)
      .unsafeRunSync()
    assertEquals(obtained, Some(update.asSpecificUpdate("3.8.4".v)))
  }

  test("scalaLTSFilter: LTS->Next with allowScalaNext") {
    val update1 =
      ("org.scala-lang".g % "scala3-compiler".a % "3.3.2" %> Nel.of("3.3.3", "3.4.0")).single
    assertEquals(scalaLTSFilter(update1, allowScalaNext = true), Right(update1))

    val update2 =
      ("org.scala-lang".g % "scala3-compiler".a % "3.9.0" %> Nel.of("3.9.1", "3.10.0")).single
    assertEquals(scalaLTSFilter(update2, allowScalaNext = true), Right(update2))
  }

  test("scalaLTSFilter: Next->Next with allowScalaNext") {
    val update =
      ("org.scala-lang".g % ("scala3-compiler", "scala3-compiler_3").a % "3.4.0" %> Nel.of(
        "3.4.1"
      )).single
    assertEquals(scalaLTSFilter(update, allowScalaNext = true), Right(update))
  }

  test("scalaLTSFilter: Scala 2 stays on Scala 2 with allowScalaNext") {
    val update =
      ("org.scala-lang".g % ("scala-library", "scala-library_2.13").a % "2.13.17" %> Nel.of(
        "2.13.18",
        "3.8.1"
      )).single
    assertEquals(
      scalaLTSFilter(update, allowScalaNext = true),
      Right(update.copy(newerVersionsWithFirstSeen = Nel.of("2.13.18").map(_.vfs)))
    )
  }

  test("localFilter: LTS->Next with updates.allowScalaNext") {
    val update = ("org.scala-lang".g % "scala3-compiler".a % "3.9.1" %> Nel.of("3.10.0")).single
    val config = RepoConfig(updates = UpdatesConfig(allowScalaNext = Some(true)).some)
    assertEquals(
      localFilter(update, config, currentTime, cooldownExempt = None),
      Right(update.asSpecificUpdate("3.10.0".v))
    )
  }

  test("localFilter: LTS->Next with updates.allowScalaNext skips RCs") {
    val update =
      ("org.scala-lang".g % "scala3-compiler".a % "3.9.1" %> Nel.of("3.10.0", "3.11.0-RC1")).single
    val config = RepoConfig(updates = UpdatesConfig(allowScalaNext = Some(true)).some)
    assertEquals(
      localFilter(update, config, currentTime, cooldownExempt = None),
      Right(update.asSpecificUpdate("3.10.0".v))
    )
  }

  test("localFilterSingle: no POM lookups with updates.allowScalaNext") {
    // A lookup of this POM would fail and leave a debug log.
    val update = ("org.scala-lang".g % "scala3-compiler".a % "3.9.0" %> Nel.of("3.10.0")).single
    val config = RepoConfig(updates = UpdatesConfig(allowScalaNext = Some(true)).some)
    val (state, filtered) =
      filterAlg.localFilterSingle(config, update, resolvers).runSA(MockState.empty).unsafeRunSync()
    assertEquals(filtered, Some(update.asSpecificUpdate("3.10.0".v)))
    assertEquals(state.trace, Vector.empty)
  }

  test("localFilter: LTS->Next is ignored and suggests updates.allowScalaNext") {
    val update =
      ("org.scala-lang".g % ("scala3-compiler", "scala3-compiler_3").a % "3.9.0" %> Nel.of(
        "3.10.0"
      )).single
    val (state, filtered) = filterAlg
      .localFilterSingle(RepoConfig.empty, update, resolvers)
      .runSA(MockState.empty)
      .unsafeRunSync()
    assertEquals(filtered, None)
    assertEquals(
      state.trace,
      Vector(
        Log(
          "Ignore org.scala-lang:(scala3-compiler, scala3-compiler_3) : 3.9.0 -> 3.10.0 (reason: not upgrading from Scala LTS to Next version; set updates.allowScalaNext = true to allow)"
        )
      )
    )
  }

  test("isScala3Lang: true") {
    val update33_24 =
      ("org.scala-lang".g % ("scala3-compiler", "scala3-compiler_3").a % "3.3.3" %> Nel.of(
        "3.4.0"
      )).single
    assert(isScala3Lang(update33_24))

    val update37_38 =
      ("org.scala-lang".g % ("scala-library", "scala-library_3").a % "3.7.4" %> Nel.of(
        "3.8.1"
      )).single
    assert(isScala3Lang(update37_38))

    val update213_38 =
      ("org.scala-lang".g % ("scala-library", "scala-library_2.13").a % "2.13.18" %> Nel.of(
        "3.8.1"
      )).single
    assert(isScala3Lang(update213_38))

    val updateSuffixed =
      ("org.scala-lang".g % "scala3-compiler_3".a % "3.3.9" %> Nel.of("3.10.1")).single
    assert(isScala3Lang(updateSuffixed))
  }

  test("isScala3Lang: false") {
    val update = ("org.scala-lang".g % "scala-compiler".a % "2.13.11" %> Nel.of("2.13.12")).single
    assert(!isScala3Lang(update))

    val updateScalaLibrary213 =
      ("org.scala-lang".g % ("scala-library", "scala-library_2.13").a % "2.13.17" %> Nel.of(
        "2.13.18"
      )).single
    assert(!isScala3Lang(updateScalaLibrary213))
  }

  test("exclude too-recent updates via config updates.cooldown") {
    val config = RepoConfig(updates =
      UpdatesConfig(cooldown =
        CooldownConfig(
          minimumAge = 5.millis
        ).some
      ).some
    )

    // exclude update that is too recent
    val update1 =
      ("eu.timepit".g % "refined".a % "1.0.0" %> VersionWithFirstSeen(
        "1.0.2".v,
        Some(Timestamp(8))
      )).single
    assertEquals(
      FilterAlg.localFilter(update1, config, Timestamp(10), cooldownExempt = None),
      Left(TooRecentForCooldown(update1))
    )

    // allow older update
    val update2 = ("eu.timepit".g % "refined".a % "1.0.0" %> VersionWithFirstSeen(
      "1.0.1".v,
      Some(Timestamp(3))
    )).single
    assertEquals(
      FilterAlg.localFilter(update2, config, Timestamp(10), cooldownExempt = None),
      Right(update2.asSoleUpdate)
    )

    val update3 = update1.copy(newerVersionsWithFirstSeen =
      update1.newerVersionsWithFirstSeen.concatNel(update2.newerVersionsWithFirstSeen)
    )
    assertEquals(
      FilterAlg.localFilter(update3, config, Timestamp(10), cooldownExempt = None),
      Right(update2.asSoleUpdate)
    )
  }

  test("dependencyOverrides can override cooldown for internal dependencies") {
    val config = RepoConfig(
      updates = UpdatesConfig(cooldown = CooldownConfig(7.days).some).some,
      dependencyOverrides = List(
        GroupRepoConfig(
          cooldown = CooldownConfig(0.seconds).some,
          dependency = UpdatePattern("com.gu".g, None, None)
        )
      ).some
    )

    val internalUpdate =
      ("com.gu".g % "widgets".a % "1.0.0" %> VersionWithFirstSeen(
        "1.0.1".v,
        Some(Timestamp(9))
      )).single
    assertEquals(
      FilterAlg.localFilter(internalUpdate, config, Timestamp(10), cooldownExempt = None),
      Right(internalUpdate.asSoleUpdate)
    )

    val externalUpdate =
      ("org.typelevel".g % "cats-core".a % "1.0.0" %> VersionWithFirstSeen(
        "1.0.1".v,
        Some(Timestamp(9))
      )).single
    assertEquals(
      FilterAlg.localFilter(externalUpdate, config, Timestamp(10), cooldownExempt = None),
      Left(TooRecentForCooldown(externalUpdate))
    )
  }

  test("dependencyOverrides can override cooldown for a wildcard groupId") {
    val config = RepoConfig(
      updates = UpdatesConfig(cooldown = CooldownConfig(7.days).some).some,
      dependencyOverrides = List(
        GroupRepoConfig(
          cooldown = CooldownConfig(0.seconds).some,
          dependency = UpdatePattern("com.example.*".g, None, None)
        )
      ).some
    )

    val internalUpdate =
      ("com.example.widgets".g % "widgets".a % "1.0.0" %> VersionWithFirstSeen(
        "1.0.1".v,
        Some(Timestamp(9))
      )).single
    assertEquals(
      FilterAlg.localFilter(internalUpdate, config, Timestamp(10), cooldownExempt = None),
      Right(internalUpdate.asSoleUpdate)
    )

    val externalUpdate =
      ("com.examples".g % "widgets".a % "1.0.0" %> VersionWithFirstSeen(
        "1.0.1".v,
        Some(Timestamp(9))
      )).single
    assertEquals(
      FilterAlg.localFilter(externalUpdate, config, Timestamp(10), cooldownExempt = None),
      Left(TooRecentForCooldown(externalUpdate))
    )
  }

  test("ignore update via config updates.ignore using a wildcard groupId") {
    val config = RepoConfig(updates =
      UpdatesConfig(ignore = List(UpdatePattern("com.example.*".g, None, None)).some).some
    )

    val ignored = ("com.example.widgets".g % "widgets".a % "1.0.0" %> Nel.of("1.0.1")).single
    assertEquals(
      FilterAlg.localFilter(ignored, config, currentTime, cooldownExempt = None),
      Left(IgnoredByConfig(ignored))
    )

    val notIgnored = ("com.example".g % "widgets".a % "1.0.0" %> Nel.of("1.0.1")).single
    assertEquals(
      FilterAlg.localFilter(notIgnored, config, currentTime, cooldownExempt = None),
      Right(notIgnored.asSpecificUpdate("1.0.1".v))
    )
  }

  test("dependencyOverrides cooldown applies only to matching candidate versions") {
    val config = RepoConfig(
      updates = UpdatesConfig(cooldown = CooldownConfig(7.days).some).some,
      dependencyOverrides = List(
        GroupRepoConfig(
          cooldown = CooldownConfig(0.seconds).some,
          dependency =
            UpdatePattern("com.gu".g, Some("widgets"), Some(VersionPattern(Some("1.0.1"))))
        )
      ).some
    )

    val update = ArtifactUpdateCandidates(
      ArtifactForUpdate(CrossDependency("com.gu".g % "widgets".a % "1.0.0")),
      Nel.of(
        VersionWithFirstSeen("1.0.1".v, Some(Timestamp(9))),
        VersionWithFirstSeen("1.0.2".v, Some(Timestamp(9)))
      )
    )

    val expected =
      ("com.gu".g % "widgets".a % "1.0.0" %> VersionWithFirstSeen(
        "1.0.1".v,
        Some(Timestamp(9))
      )).single

    assertEquals(
      FilterAlg.localFilter(update, config, Timestamp(10), cooldownExempt = None),
      Right(expected.asSoleUpdate)
    )
  }

  private val vulnerabilityFilterAlg =
    MockContext.context(MockConfig.config.copy(enableVulnerabilityCheck = true)).filterAlg

  private val cooldownConfig =
    RepoConfig(updates = UpdatesConfig(cooldown = CooldownConfig(7.days).some).some)

  private val refinedUpdate = ("eu.timepit".g % "refined".a % "1.0.0" %> Nel.of("1.0.1")).single

  private val refinedTooRecent =
    Log("Ignore eu.timepit:refined : 1.0.0 -> 1.0.1 (reason: too recent for cooldown config)")

  private def osvQuery(versions: String*): Json =
    Json.obj("queries" -> Json.fromValues(versions.map { version =>
      json"""{
        "package": { "ecosystem": "Maven", "name": "eu.timepit:refined" },
        "version": $version
      }"""
    }))

  private def osvState(
      queryBatchResponse: MockEff[Response[MockEff]],
      expectedQuery: Json = osvQuery("1.0.0", "1.0.1")
  ): MockState =
    MockState.empty.copy(clientResponses = HttpApp[MockEff] {
      case request @ POST -> Root / "v1" / "querybatch" =>
        request.as[Json].flatMap { body =>
          if (body == expectedQuery) queryBatchResponse else BadRequest(body)
        }
      case _ => NotFound()
    })

  test("cooldown is skipped for a version that fixes a vulnerability") {
    val state = osvState(Ok(json"""{ "results": [{ "vulns": [{ "id": "GHSA-1" }] }, {}] }"""))
    val (obtainedState, obtained) = vulnerabilityFilterAlg
      .localFilterSingle(cooldownConfig, refinedUpdate, resolvers)
      .runSA(state)
      .unsafeRunSync()
    assertEquals(obtained, Some(refinedUpdate.asSoleUpdate))
    assert(
      clue(obtainedState.trace).contains(
        Log("Skip cooldown for eu.timepit:refined:1.0.1 (fixes GHSA-1)")
      )
    )
  }

  test("cooldown applies to a version that fixes no vulnerability") {
    val state = osvState(Ok(json"""{
      "results": [{ "vulns": [{ "id": "GHSA-1" }] }, { "vulns": [{ "id": "GHSA-1" }] }]
    }"""))
    val (obtainedState, obtained) = vulnerabilityFilterAlg
      .localFilterSingle(cooldownConfig, refinedUpdate, resolvers)
      .runSA(state)
      .unsafeRunSync()
    assertEquals(obtained, None)
    assert(clue(obtainedState.trace).contains(refinedTooRecent))
  }

  test("cooldown.skipForVulnerabilityCheck = false keeps cooldown without OSV call") {
    val config = RepoConfig(updates =
      UpdatesConfig(cooldown =
        CooldownConfig(7.days, skipForVulnerabilityCheck = Some(false)).some
      ).some
    )
    val (obtainedState, obtained) = vulnerabilityFilterAlg
      .localFilterSingle(config, refinedUpdate, resolvers)
      .runSA(osvState(InternalServerError()))
      .unsafeRunSync()
    assertEquals(obtained, None)
    assertEquals(obtainedState.trace, Vector(refinedTooRecent))
  }

  test("dependencyOverrides can keep cooldown for vulnerability fixes") {
    val config = cooldownConfig.copy(dependencyOverrides =
      List(
        GroupRepoConfig(
          cooldown = CooldownConfig(7.days, skipForVulnerabilityCheck = Some(false)).some,
          dependency = UpdatePattern("eu.timepit".g, None, None)
        )
      ).some
    )
    val (obtainedState, obtained) = vulnerabilityFilterAlg
      .localFilterSingle(config, refinedUpdate, resolvers)
      .runSA(osvState(InternalServerError()))
      .unsafeRunSync()
    assertEquals(obtained, None)
    assertEquals(obtainedState.trace, Vector(refinedTooRecent))
  }

  test("vulnerabilityCheck.exclude keeps cooldown without OSV call") {
    val config = cooldownConfig.copy(vulnerabilityCheck =
      VulnerabilityCheckConfig(Some(List(ArtifactPattern("eu.timepit".g, None)))).some
    )
    val (obtainedState, obtained) = vulnerabilityFilterAlg
      .localFilterSingle(config, refinedUpdate, resolvers)
      .runSA(osvState(InternalServerError()))
      .unsafeRunSync()
    assertEquals(obtained, None)
    assertEquals(obtainedState.trace, Vector(refinedTooRecent))
  }

  test("cooldown is skipped for the version that fixes the most vulnerabilities") {
    val update = ("eu.timepit".g % "refined".a % "1.0.0" %> Nel.of("1.0.1", "1.0.2")).single
    val state = osvState(
      Ok(json"""{
        "results": [
          { "vulns": [{ "id": "GHSA-1" }, { "id": "GHSA-2" }] },
          { "vulns": [{ "id": "GHSA-2" }] },
          {}
        ]
      }"""),
      osvQuery("1.0.0", "1.0.1", "1.0.2")
    )
    val (obtainedState, obtained) = vulnerabilityFilterAlg
      .localFilterSingle(cooldownConfig, update, resolvers)
      .runSA(state)
      .unsafeRunSync()
    assertEquals(obtained, Some(update.asSpecificUpdate("1.0.2".v)))
    assert(
      clue(obtainedState.trace).contains(
        Log("Skip cooldown for eu.timepit:refined:1.0.2 (fixes GHSA-1, GHSA-2)")
      )
    )
  }

  test("cooldown is skipped for the lowest of equal vulnerability fixes") {
    val update = ("eu.timepit".g % "refined".a % "1.0.0" %> Nel.of("1.0.1", "1.0.2")).single
    val state = osvState(
      Ok(json"""{ "results": [{ "vulns": [{ "id": "GHSA-1" }] }, {}, {}] }"""),
      osvQuery("1.0.0", "1.0.1", "1.0.2")
    )
    val obtained = vulnerabilityFilterAlg
      .localFilterSingle(cooldownConfig, update, resolvers)
      .runA(state)
      .unsafeRunSync()
    assertEquals(obtained, Some(update.asSpecificUpdate("1.0.1".v)))
  }

  private val updateWithOldFix = ArtifactUpdateCandidates(
    ArtifactForUpdate(CrossDependency("eu.timepit".g % "refined".a % "1.0.0")),
    Nel.of(VersionWithFirstSeen("1.0.1".v, Some(Timestamp(0))), "1.0.2".vfs)
  )

  test("cooldown is not skipped when the version out of cooldown already fixes it") {
    val state = osvState(
      Ok(json"""{ "results": [{}, {}] }"""),
      osvQuery("1.0.1", "1.0.2")
    )
    val (obtainedState, obtained) = vulnerabilityFilterAlg
      .localFilterSingle(cooldownConfig, updateWithOldFix, resolvers)
      .runSA(state)
      .unsafeRunSync()
    assertEquals(obtained, Some(updateWithOldFix.asSpecificUpdate("1.0.1".v)))
    assertEquals(
      obtainedState.trace.collect { case Log((_, message)) => message },
      Vector(
        "Query OSV for eu.timepit:refined:1.0.1, eu.timepit:refined:1.0.2"
      )
    )
  }

  test("cooldown is skipped when the version out of cooldown is still affected") {
    val state = osvState(
      Ok(json"""{
        "results": [{ "vulns": [{ "id": "GHSA-1" }] }, {}]
      }"""),
      osvQuery("1.0.1", "1.0.2")
    )
    val (obtainedState, obtained) = vulnerabilityFilterAlg
      .localFilterSingle(cooldownConfig, updateWithOldFix, resolvers)
      .runSA(state)
      .unsafeRunSync()
    assertEquals(obtained, Some(updateWithOldFix.asSpecificUpdate("1.0.2".v)))
    assert(
      clue(obtainedState.trace).contains(
        Log("Skip cooldown for eu.timepit:refined:1.0.2 (fixes GHSA-1)")
      )
    )
  }

  test("cooldown is skipped when the version out of cooldown introduces a vulnerability") {
    val state = osvState(
      Ok(json"""{ "results": [{ "vulns": [{ "id": "GHSA-1" }] }, {}] }"""),
      osvQuery("1.0.1", "1.0.2")
    )
    val (obtainedState, obtained) = vulnerabilityFilterAlg
      .localFilterSingle(cooldownConfig, updateWithOldFix, resolvers)
      .runSA(state)
      .unsafeRunSync()
    assertEquals(obtained, Some(updateWithOldFix.asSpecificUpdate("1.0.2".v)))
    assert(
      clue(obtainedState.trace).contains(
        Log("Skip cooldown for eu.timepit:refined:1.0.2 (fixes GHSA-1)")
      )
    )
  }

  test("cooldown is not skipped for a fix that would not be selected") {
    val update = ("eu.timepit".g % "refined".a % "1.0.0" %> Nel.of("1.0.1-RC1", "1.0.1")).single
    val state = osvState(Ok(json"""{ "results": [{ "vulns": [{ "id": "GHSA-1" }] }, {}] }"""))
    val (obtainedState, obtained) = vulnerabilityFilterAlg
      .localFilterSingle(cooldownConfig, update, resolvers)
      .runSA(state)
      .unsafeRunSync()
    assertEquals(obtained, Some(update.asSpecificUpdate("1.0.1".v)))
    assert(
      clue(obtainedState.trace).contains(
        Log("Skip cooldown for eu.timepit:refined:1.0.1 (fixes GHSA-1)")
      )
    )
  }

  test("cooldown is not skipped for a fix that loses to an older version") {
    val update = ArtifactUpdateCandidates(
      ArtifactForUpdate(CrossDependency("eu.timepit".g % "refined".a % "1.0.0")),
      Nel.of(VersionWithFirstSeen("1.0.1".v, Some(Timestamp(0))), "2.0.0".vfs)
    )
    val (obtainedState, obtained) = vulnerabilityFilterAlg
      .localFilterSingle(cooldownConfig, update, resolvers)
      .runSA(osvState(InternalServerError()))
      .unsafeRunSync()
    assertEquals(obtained, Some(update.asSpecificUpdate("1.0.1".v)))
    assertEquals(obtainedState.trace, Vector.empty)
  }

  test("cooldown applies when the vulnerability check fails") {
    val (obtainedState, obtained) = vulnerabilityFilterAlg
      .localFilterSingle(cooldownConfig, refinedUpdate, resolvers)
      .runSA(osvState(InternalServerError()))
      .unsafeRunSync()
    assertEquals(obtained, None)
    assert(obtainedState.trace.exists {
      case Log((Some(_), "Vulnerability check failed")) => true
      case _                                            => false
    })
    assert(clue(obtainedState.trace).contains(refinedTooRecent))
  }

  test("ignore update via config updates.ignore using version change") {
    val config = RepoConfig(updates =
      UpdatesConfig(ignore =
        List(
          UpdatePattern("*".g, None, VersionPattern(change = SemVer.Change.Major.some).some)
        ).some
      ).some
    )

    val major = ("com.example".g % "widgets".a % "1.0.0" %> Nel.of("2.1.0")).single
    assertEquals(
      localFilter(major, config, currentTime, cooldownExempt = None),
      Left(IgnoredByConfig(major))
    )

    val minor = ("com.example".g % "widgets".a % "2.0.0" %> Nel.of("2.1.0")).single
    assertEquals(
      localFilter(minor, config, currentTime, cooldownExempt = None),
      Right(minor.asSoleUpdate)
    )

    val earlyMajor = ("com.example".g % "widgets".a % "0.1.0" %> Nel.of("0.2.0")).single
    assertEquals(
      localFilter(earlyMajor, config, currentTime, cooldownExempt = None),
      Left(IgnoredByConfig(earlyMajor))
    )
  }

  test("select next candidate when version change filters out an earlier series") {
    val config = RepoConfig(updates =
      UpdatesConfig(allow =
        List(
          UpdatePattern("*".g, None, VersionPattern(change = SemVer.Change.Minor.some).some)
        ).some
      ).some
    )

    val update = ("com.example".g % "widgets".a % "1.0.0" %> Nel.of("1.0.1", "1.1.0")).single
    assertEquals(
      localFilter(update, config, currentTime, cooldownExempt = None),
      Right(update.asSpecificUpdate("1.1.0".v))
    )
  }

  test("dependencyOverrides can set a cooldown for major updates") {
    val config = RepoConfig(
      dependencyOverrides = List(
        GroupRepoConfig(
          cooldown = CooldownConfig(7.days).some,
          dependency = UpdatePattern(
            "com.example".g,
            None,
            VersionPattern(change = SemVer.Change.Major.some).some
          )
        )
      ).some
    )

    val major =
      ("com.example".g % "widgets".a % "1.0.0" %> VersionWithFirstSeen(
        "2.0.0".v,
        Some(Timestamp(9))
      )).single
    assertEquals(
      localFilter(major, config, Timestamp(10), cooldownExempt = None),
      Left(TooRecentForCooldown(major))
    )

    val minor =
      ("com.example".g % "widgets".a % "1.0.0" %> VersionWithFirstSeen(
        "1.1.0".v,
        Some(Timestamp(9))
      )).single
    assertEquals(
      localFilter(minor, config, Timestamp(10), cooldownExempt = None),
      Right(minor.asSoleUpdate)
    )
  }

  private val patchCooldownConfig = RepoConfig(
    updates = UpdatesConfig(cooldown = CooldownConfig(5.millis).some).some,
    dependencyOverrides = List(
      GroupRepoConfig(
        cooldown = CooldownConfig(1.millis).some,
        dependency = UpdatePattern(
          "com.example".g,
          None,
          VersionPattern(change = SemVer.Change.Patch.some).some
        )
      )
    ).some
  )

  test("dependencyOverrides patch cooldown applies to a new minor's patches once its .0 passed") {
    val oldMinor = ArtifactUpdateCandidates(
      ArtifactForUpdate(CrossDependency("com.example".g % "widgets".a % "1.0.0")),
      Nel.of(
        VersionWithFirstSeen("1.1.0".v, Some(Timestamp(3))),
        VersionWithFirstSeen("1.1.1".v, Some(Timestamp(8))),
        VersionWithFirstSeen("1.1.2".v, Some(Timestamp(9)))
      )
    )
    assertEquals(
      localFilter(oldMinor, patchCooldownConfig, Timestamp(10), cooldownExempt = None),
      Right(oldMinor.asSpecificUpdate("1.1.1".v))
    )

    val recentMinor = ArtifactUpdateCandidates(
      ArtifactForUpdate(CrossDependency("com.example".g % "widgets".a % "1.0.0")),
      Nel.of(
        VersionWithFirstSeen("1.1.0".v, Some(Timestamp(8))),
        VersionWithFirstSeen("1.1.1".v, Some(Timestamp(8)))
      )
    )
    assertEquals(
      localFilter(recentMinor, patchCooldownConfig, Timestamp(10), cooldownExempt = None),
      Left(TooRecentForCooldown(recentMinor))
    )
  }

  test("cooldown is counted from a new major's .0 and then a new minor's .0") {
    val config = RepoConfig(
      updates = UpdatesConfig(cooldown = CooldownConfig(8.millis).some).some,
      dependencyOverrides = List(
        GroupRepoConfig(
          cooldown = CooldownConfig(4.millis).some,
          dependency = UpdatePattern(
            "com.example".g,
            None,
            VersionPattern(change = SemVer.Change.Minor.some).some
          )
        ),
        GroupRepoConfig(
          cooldown = CooldownConfig(1.millis).some,
          dependency = UpdatePattern(
            "com.example".g,
            None,
            VersionPattern(change = SemVer.Change.Patch.some).some
          )
        )
      ).some
    )
    val update = ArtifactUpdateCandidates(
      ArtifactForUpdate(CrossDependency("com.example".g % "widgets".a % "1.0.0")),
      Nel.of(
        VersionWithFirstSeen("2.0.0".v, Some(Timestamp(1))),
        VersionWithFirstSeen("2.1.0".v, Some(Timestamp(5))),
        VersionWithFirstSeen("2.1.1".v, Some(Timestamp(8))),
        VersionWithFirstSeen("2.2.0".v, Some(Timestamp(7))),
        VersionWithFirstSeen("2.2.1".v, Some(Timestamp(9)))
      )
    )
    assertEquals(
      localFilter(update, config, Timestamp(10), cooldownExempt = None),
      Right(update.asSpecificUpdate("2.1.1".v))
    )
  }

  test("cooldown is counted from a .0 even when it is ignored") {
    val config = patchCooldownConfig.copy(updates =
      UpdatesConfig(
        cooldown = CooldownConfig(5.millis).some,
        ignore = List(
          UpdatePattern("com.example".g, None, VersionPattern(exact = "1.1.0".some).some)
        ).some
      ).some
    )
    val update = ArtifactUpdateCandidates(
      ArtifactForUpdate(CrossDependency("com.example".g % "widgets".a % "1.0.0")),
      Nel.of(
        VersionWithFirstSeen("1.1.0".v, Some(Timestamp(3))),
        VersionWithFirstSeen("1.1.1".v, Some(Timestamp(8)))
      )
    )
    assertEquals(
      localFilter(update, config, Timestamp(10), cooldownExempt = None),
      Right(update.asSpecificUpdate("1.1.1".v))
    )
  }

  test("cooldown applies to a new minor despite an aged pre-release") {
    val config = RepoConfig(
      updates = UpdatesConfig(cooldown = CooldownConfig(3.millis).some).some,
      dependencyOverrides = List(
        GroupRepoConfig(
          cooldown = CooldownConfig(8.millis).some,
          dependency = UpdatePattern(
            "com.example".g,
            None,
            VersionPattern(change = SemVer.Change.Major.some).some
          )
        )
      ).some
    )
    val preRelease =
      ("com.example".g % "widgets".a % "1.0.0" %> VersionWithFirstSeen(
        "2.0.0-CR1".v,
        Some(Timestamp(0))
      )).single
    val update = preRelease.copy(newerVersionsWithFirstSeen =
      preRelease.newerVersionsWithFirstSeen :+
        VersionWithFirstSeen("2.0.0".v, Some(Timestamp(5))) :+
        VersionWithFirstSeen("2.1.0".v, Some(Timestamp(6)))
    )
    assertEquals(
      localFilter(update, config, Timestamp(10), cooldownExempt = None),
      Right(update.asSpecificUpdate("2.0.0-CR1".v))
    )
  }

  test("cooldown applies to a patch despite an aged version with build metadata") {
    val preRelease =
      ("com.example".g % "widgets".a % "1.0.0" %> VersionWithFirstSeen(
        "2.0.0+RC1".v,
        Some(Timestamp(0))
      )).single
    val update = preRelease.copy(newerVersionsWithFirstSeen =
      preRelease.newerVersionsWithFirstSeen :+
        VersionWithFirstSeen("2.0.0".v, Some(Timestamp(6))) :+
        VersionWithFirstSeen("2.0.1".v, Some(Timestamp(8)))
    )
    assertEquals(
      localFilter(update, patchCooldownConfig, Timestamp(10), cooldownExempt = None),
      Left(NoSuitableNextVersion(preRelease))
    )
  }

  test("cooldown applies to a new major despite an aged version that is not SemVer") {
    val config = RepoConfig(
      updates = UpdatesConfig(
        cooldown = CooldownConfig(1.millis).some,
        ignore = List(
          UpdatePattern("com.example".g, None, VersionPattern(exact = "1.0.0.1".some).some)
        ).some
      ).some,
      dependencyOverrides = List(
        GroupRepoConfig(
          cooldown = CooldownConfig(5.millis).some,
          dependency = UpdatePattern(
            "com.example".g,
            None,
            VersionPattern(change = SemVer.Change.Major.some).some
          )
        )
      ).some
    )
    val major =
      ("com.example".g % "widgets".a % "1.0.0" %> VersionWithFirstSeen(
        "2.0.0".v,
        Some(Timestamp(8))
      )).single
    val update = major.copy(newerVersionsWithFirstSeen =
      VersionWithFirstSeen("1.0.0.1".v, Some(Timestamp(0))) :: major.newerVersionsWithFirstSeen
    )
    assertEquals(
      localFilter(update, config, Timestamp(10), cooldownExempt = None),
      Left(TooRecentForCooldown(major))
    )
  }
}

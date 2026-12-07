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
import io.circe.parser.decode
import java.time.{Instant, LocalDateTime, ZoneOffset}
import munit.FunSuite
import org.http4s.circe.*
import org.http4s.dsl.Http4sDsl
import org.http4s.HttpApp
import org.scalasteward.core.TestInstances.dummyRepoCache
import org.scalasteward.core.TestSyntax.*
import org.scalasteward.core.data.Resolver.MavenRepository
import org.scalasteward.core.data.{DependencyInfo, Repo, RepoData, Scope, Update}
import org.http4s.syntax.literals.*
import org.scalasteward.core.forge.data.{PullRequestNumber, PullRequestState}
import org.scalasteward.core.git.{branchFor, Sha1}
import org.scalasteward.core.mock.MockConfig.config
import org.scalasteward.core.mock.MockContext
import org.scalasteward.core.mock.MockContext.context.{pruningAlg, pullRequestRepository}
import org.scalasteward.core.mock.MockState.TraceEntry.{Cmd, Log}
import org.scalasteward.core.mock.{MockEff, MockEffOps, MockState}
import org.scalasteward.core.nurture.{ClosedReason, PullRequestData}
import org.scalasteward.core.repocache.RepoCache
import org.scalasteward.core.repoconfig.*
import org.scalasteward.core.update.data.UpdateState.DependencyOutdated
import org.scalasteward.core.util.{Nel, Timestamp}
import org.scalasteward.core.vulnerability.ClearOsvCache
import scala.concurrent.duration.*

class PruningAlgTest extends FunSuite with Http4sDsl[MockEff] with ClearOsvCache {
  private val securityCurrent = "org.example".g % "library".a % "1.0.0"
  private val securityNext = securityCurrent.copy(version = "1.1.0".v)
  private val securityUpdate = (securityCurrent %> "1.1.0").single
  private val securityOutdated = DependencyOutdated(securityUpdate.crossDependency, securityUpdate)
  private val vulnerabilityEnabledPruningAlg =
    MockContext.context(config.copy(enableVulnerabilityCheck = true)).pruningAlg

  private def osvQuery(dependency: org.scalasteward.core.data.Dependency): Json =
    Json.obj(
      "package" -> Json.obj(
        "ecosystem" -> Json.fromString("Maven"),
        "name" -> Json.fromString(s"${dependency.groupId}:${dependency.artifactId.crossName}")
      ),
      "version" -> Json.fromString(dependency.version.value)
    )

  private def osvState(currentIds: List[String], nextIds: List[String]): MockState = {
    val expectedQuery =
      Json.obj("queries" -> Json.arr(osvQuery(securityCurrent), osvQuery(securityNext)))
    def result(ids: List[String]): Json =
      if (ids.isEmpty) Json.obj()
      else
        Json.obj("vulns" -> Json.fromValues(ids.map(id => Json.obj("id" -> Json.fromString(id)))))

    MockState.empty.copy(clientResponses = HttpApp[MockEff] {
      case request @ POST -> Root / "v1" / "querybatch" =>
        request.as[Json].flatMap { body =>
          if (body == expectedQuery)
            Ok(Json.obj("results" -> Json.arr(result(currentIds), result(nextIds))))
          else BadRequest(body)
        }
      case _ => NotFound()
    })
  }

  private def frequencyConfig(
      skip: Option[Boolean],
      overrideSkip: Option[Boolean] = None
  ): RepoConfig = {
    val rootPullRequests = PullRequestsConfig(
      frequency = Some(PullRequestFrequency.Timespan(30.days)),
      frequencySpread = Some(Duration.Zero),
      skipFrequencyForVulnerabilityCheck = skip
    )
    val dependencyOverrides = overrideSkip
      .map { value =>
        List(
          GroupRepoConfig(
            pullRequests = PullRequestsConfig(
              frequency = Some(PullRequestFrequency.Timespan(30.days)),
              frequencySpread = Some(Duration.Zero),
              skipFrequencyForVulnerabilityCheck = Some(value)
            ),
            dependency = UpdatePattern("org.example".g, None, None)
          )
        )
      }
      .orElse {
        Option.when(skip.isDefined) {
          List(
            GroupRepoConfig(
              pullRequests = PullRequestsConfig(
                frequency = Some(PullRequestFrequency.Timespan(30.days)),
                frequencySpread = Some(Duration.Zero)
              ),
              dependency = UpdatePattern("org.example".g, None, None)
            )
          )
        }
      }
    RepoConfig(
      pullRequests = rootPullRequests.some,
      dependencyOverrides = dependencyOverrides
    )
  }

  private def frequencyAllowed(repoConfig: RepoConfig, state: MockState): (MockState, Boolean) =
    vulnerabilityEnabledPruningAlg
      .newPullRequestsAllowed(
        securityOutdated,
        now = Timestamp(1.day.toMillis),
        repoLastPrCreatedAt = Some(Timestamp(0)),
        artifactLastPrCreatedAt = Some(Timestamp(0)),
        repoConfig = repoConfig
      )
      .runSA(state)
      .unsafeRunSync()

  test("vulnerability fix skips a blocking pull request frequency") {
    val (state, allowed) = frequencyAllowed(
      frequencyConfig(skip = Some(true)),
      osvState(List("GHSA-fixed"), Nil)
    )

    assert(allowed)
    assert(
      state.trace.contains(
        Log("Skip pull request frequency for org.example:library (fixes a vulnerability)")
      )
    )
  }

  test("pull request override inherits repository vulnerability frequency setting") {
    val (state, allowed) = frequencyAllowed(
      frequencyConfig(skip = Some(false)),
      MockState.empty
    )

    assert(!allowed)
    assert(!state.trace.contains(Log("Vulnerability check failed")))
  }

  test("explicit dependency override enables the vulnerability frequency bypass") {
    val (state, allowed) = frequencyAllowed(
      frequencyConfig(skip = Some(false), overrideSkip = Some(true)),
      osvState(List("GHSA-fixed"), Nil)
    )

    assert(allowed)
    assert(
      state.trace.contains(
        Log("Skip pull request frequency for org.example:library (fixes a vulnerability)")
      )
    )
  }

  test("update with no fixed advisory still observes pull request frequency") {
    val (state, allowed) = frequencyAllowed(
      frequencyConfig(skip = Some(true)),
      osvState(List("GHSA-still-affected"), List("GHSA-still-affected"))
    )

    assert(!allowed)
    assert(state.trace.exists {
      case Log((_, message)) =>
        message.startsWith("Ignoring outdated dependency org.example:library for")
      case _ => false
    })
  }

  test("needsAttention") {
    val repo = Repo("fthomas", "scalafix-test")
    val Right(repoCache) = decode[RepoCache](
      s"""|{
          |  "sha1": "12def27a837ba6dc9e17406cbbe342fba3527c14",
          |  "dependencyInfos": [],
          |  "maybeRepoConfig": {
          |    "pullRequests": {
          |      "frequency": "@daily"
          |    }
          |  }
          |}""".stripMargin
    ): @unchecked
    val pullRequestsFile =
      config.workspace / "store/pull_requests/v2/github/fthomas/scalafix-test/pull_requests.json"
    val pullRequestsContent =
      s"""|{
          |  "https://github.com/fthomas/scalafix-test/pull/27" : {
          |    "baseSha1" : "12def27a837ba6dc9e17406cbbe342fba3527c14",
          |    "update" : {
          |      "ForArtifactId" : {
          |        "crossDependency" : [
          |          {
          |            "groupId" : "org.scalatest",
          |            "artifactId" : {
          |              "name" : "scalatest",
          |              "maybeCrossName" : "scalatest_2.12"
          |            },
          |            "version" : "3.0.8",
          |            "sbtVersion" : null,
          |            "scalaVersion" : null,
          |            "configurations" : null
          |          }
          |        ],
          |        "newerVersions" : [
          |          "3.1.0"
          |        ],
          |        "newerGroupId" : null
          |      }
          |    },
          |    "state" : "open",
          |    "entryCreatedAt" : 1581969227183
          |  }
          |}""".stripMargin
    val initial = MockState.empty.addFiles(pullRequestsFile -> pullRequestsContent).unsafeRunSync()
    val data = RepoData(repo, repoCache, repoCache.maybeRepoConfig.getOrElse(RepoConfig.empty))
    val state = pruningAlg.findUpdates(data).runS(initial).unsafeRunSync()
    val expected = initial.copy(
      trace = Vector(
        Log("Find updates for fthomas/scalafix-test"),
        Log("Found 0 updates"),
        Cmd("read", pullRequestsFile.toString),
        Log("fthomas/scalafix-test is up-to-date")
      )
    )
    assertEquals(state, expected)
  }

  test("needsAttention: update scala-library") {
    val repo = Repo("pruning-test", "repo3")
    val Right(repoCache) = decode[RepoCache](
      s"""|{
          |  "sha1": "12def27a837ba6dc9e17406cbbe342fba3527c14",
          |  "dependencyInfos" : [
          |    {
          |      "value" : [
          |        {
          |          "dependency" : {
          |            "groupId" : "org.scala-lang",
          |            "artifactId" : {
          |              "name" : "scala-library",
          |              "maybeCrossName" : null
          |            },
          |            "version" : "2.12.10",
          |            "sbtVersion" : null,
          |            "scalaVersion" : null,
          |            "configurations" : null
          |          },
          |          "filesContainingVersion" : [
          |            "build.sbt"
          |          ]
          |        }
          |      ],
          |      "resolvers" : [
          |        {
          |          "MavenRepository" : {
          |            "name" : "public",
          |            "location" : "https://foobar.org/maven2/",
          |            "headers" : []
          |          }
          |        }
          |      ]
          |    }
          |  ],
          |  "maybeRepoConfig": {
          |    "updates" : {
          |      "includeScala" : "yes"
          |    }
          |  }
          |}""".stripMargin
    ): @unchecked
    val pullRequestsFile =
      config.workspace / s"store/pull_requests/v2/github/${repo.toPath}/pull_requests.json"
    val pullRequestsContent =
      s"""|{
          |  "https://github.com/${repo.toPath}/pull/27" : {
          |    "baseSha1" : "12def27a837ba6dc9e17406cbbe342fba3527c14",
          |    "update" : {
          |      "ForArtifactId" : {
          |        "crossDependency" : [
          |          {
          |            "groupId" : "org.scalatest",
          |            "artifactId" : {
          |              "name" : "scalatest",
          |              "maybeCrossName" : "scalatest_2.12"
          |            },
          |            "version" : "3.0.8",
          |            "sbtVersion" : null,
          |            "scalaVersion" : null,
          |            "configurations" : null
          |          }
          |        ],
          |        "newerVersions" : [
          |          "3.1.0"
          |        ],
          |        "newerGroupId" : null
          |      }
          |    },
          |    "state" : "open",
          |    "entryCreatedAt" : 1581969227183
          |  }
          |}""".stripMargin
    val versionsFile =
      config.workspace / "store/versions/v2/https/foobar.org/maven2/org/scala-lang/scala-library/versions.json"
    val versionsContent =
      s"""|{
          |  "updatedAt" : 9999999999999,
          |  "versions" : [
          |    "2.12.9",
          |    "2.12.10",
          |    "2.12.11",
          |    "2.13.0",
          |    "2.13.1"
          |  ]
          |}
          |""".stripMargin
    val initial = MockState.empty
      .addFiles(pullRequestsFile -> pullRequestsContent, versionsFile -> versionsContent)
      .unsafeRunSync()
    val data = RepoData(repo, repoCache, repoCache.maybeRepoConfig.getOrElse(RepoConfig.empty))
    val state = pruningAlg.findUpdates(data).runS(initial).unsafeRunSync()
    val expected = initial.copy(
      trace = Vector(
        Log(s"Find updates for ${repo.show}"),
        Cmd("read", versionsFile.toString),
        Cmd("read", pullRequestsFile.toString),
        Cmd("read", versionsFile.toString),
        Log("Found 1 update:\n  org.scala-lang:scala-library : 2.12.10 -> 2.12.11"),
        Log(
          s"${repo.show} is outdated:\n  new version: org.scala-lang:scala-library : 2.12.10 -> 2.12.11"
        )
      )
    )
    assertEquals(state, expected)
  }

  for {
    (description, updatesConfig, hint) <- List(
      ("", None, "to let it catch up, add this dependency to updates.allowOvertakingUpdates"),
      (
        " if excluded",
        Some(
          UpdatesConfig(
            allowOvertakingUpdates = Some(List(UpdatePattern("*".g, None, None))),
            disallowOvertakingUpdates = Some(List(UpdatePattern("org.scala-lang".g, None, None)))
          )
        ),
        "excluded by updates.disallowOvertakingUpdates"
      )
    )
  } test(s"needsAttention: no overtaking updates$description") {
    val repo = Repo("pruning-test", "repo5")
    val repoCache = dummyRepoCache.copy(dependencyInfos =
      List(
        Scope(
          List(
            DependencyInfo("org.scala-lang".g % "scala-library".a % "2.12.14", List("build.sbt")),
            DependencyInfo("org.scala-lang".g % "scala-library".a % "2.13.5", List("build.sbt"))
          ),
          List(MavenRepository("public", "https://repo5.org/maven/", None, None))
        )
      )
    )
    val data = RepoData(repo, repoCache, RepoConfig(updates = updatesConfig))
    val versionsFile =
      config.workspace / "store/versions/v2/https/repo5.org/maven/org/scala-lang/scala-library/versions.json"
    val versionsContent =
      s"""|{
          |  "updatedAt" : 9999999999999,
          |  "versions" : [
          |    "2.12.13",
          |    "2.13.5"
          |  ]
          |}""".stripMargin
    (for {
      initial <- MockState.empty.addFiles(versionsFile -> versionsContent)
      // This should not propose an update from 2.12.14 to 2.13.5.
      stateAndUpdates <- pruningAlg.findUpdates(data).map(_.needingAttention).runSA(initial)
    } yield {
      val (state, updateStates) = stateAndUpdates
      assertEquals(updateStates, None)
      val hints = state.trace.collect {
        case Log((_, message)) if message.contains("OvertakingUpdates") => message
      }
      assertEquals(
        hints,
        Vector(
          s"Ignore org.scala-lang:scala-library : 2.12.14 -> 2.13.5 (reason: would overtake another version used in this repository; $hint)"
        )
      )
    }).unsafeRunSync()
  }

  private val awaitilityPatterns = Some(List(UpdatePattern("org.awaitility".g, None, None)))

  private def awaitilityUpdates(
      currentVersion: String,
      updatesConfig: UpdatesConfig = UpdatesConfig(),
      latestVersion: String = "4.4.0"
  ): List[(String, String)] =
    awaitilityUpdatesForVersions(List(currentVersion), updatesConfig, latestVersion)

  private def awaitilityUpdatesForVersions(
      currentVersions: List[String],
      updatesConfig: UpdatesConfig,
      latestVersion: String = "4.4.0",
      includeScala: Boolean = false
  ): List[(String, String)] = {
    val repo = Repo("pruning-test", "awaitility")
    val resolver = MavenRepository("public", "https://awaitility.test/maven/", None, None)
    val dependencies = (currentVersions :+ "4.4.0").map { version =>
      "org.awaitility".g % "awaitility".a % version % "test"
    } ++ Option
      .when(includeScala) {
        List("2.12.14", "2.13.5").map("org.scala-lang".g % "scala-library".a % _)
      }
      .toList
      .flatten
    val repoCache = dummyRepoCache.copy(dependencyInfos = dependencies.zipWithIndex.map {
      case (dependency, index) =>
        Scope(
          List(DependencyInfo(dependency, List(s"sample-$index/build.sbt"))),
          List(resolver)
        )
    })
    val data = RepoData(repo, repoCache, RepoConfig(updates = Some(updatesConfig)))
    val versionsFile = config.workspace /
      "store/versions/v2/https/awaitility.test/maven/org/awaitility/awaitility/versions.json"
    val versionsContent = Json
      .obj(
        "updatedAt" -> Json.fromLong(9999999999999L),
        "versions" -> Json.fromValues(
          (currentVersions ++ List("4.4.0", latestVersion)).distinct.map(Json.fromString)
        )
      )
      .noSpaces
    val scalaVersionsFile = config.workspace /
      "store/versions/v2/https/awaitility.test/maven/org/scala-lang/scala-library/versions.json"
    val scalaVersionsContent =
      """{"updatedAt":9999999999999,"versions":["2.12.14","2.13.5"]}"""

    (for {
      initial <- MockState.empty.addFiles(
        versionsFile -> versionsContent,
        scalaVersionsFile -> scalaVersionsContent
      )
      updateStates <- pruningAlg.findUpdates(data).map(_.needingAttention).runA(initial)
    } yield updateStates.toList
      .flatMap(_.toList)
      .map(state => state.update.currentVersion.value -> state.update.nextVersion.value)
      .sorted).unsafeRunSync()
  }

  List("3.1.6", "4.3.0").foreach { currentVersion =>
    test(
      s"needsAttention: reaching an existing version from $currentVersion is blocked by default"
    ) {
      assertEquals(awaitilityUpdates(currentVersion), Nil)
    }

    test(s"needsAttention: explicitly disallow reaching an existing version from $currentVersion") {
      val updatesConfig = UpdatesConfig(allowOvertakingUpdates = Some(Nil))
      assertEquals(awaitilityUpdates(currentVersion, updatesConfig), Nil)
    }

    test(s"needsAttention: allow reaching an existing version from $currentVersion after refresh") {
      val updatesConfig = UpdatesConfig(allowOvertakingUpdates = awaitilityPatterns)
      assertEquals(
        awaitilityUpdates(currentVersion, updatesConfig),
        List(currentVersion -> "4.4.0")
      )
    }
  }

  test("needsAttention: allow passing an existing version") {
    val updatesConfig = UpdatesConfig(allowOvertakingUpdates = awaitilityPatterns)
    assertEquals(
      awaitilityUpdates("4.3.0", latestVersion = "4.5.0"),
      List("4.4.0" -> "4.5.0")
    )
    assertEquals(
      awaitilityUpdates("4.3.0", updatesConfig, latestVersion = "4.5.0"),
      List("4.3.0" -> "4.5.0", "4.4.0" -> "4.5.0")
    )
  }

  test("needsAttention: overtaking opt-in still respects pins") {
    val updatesConfig = UpdatesConfig(
      allowOvertakingUpdates = awaitilityPatterns,
      pin = Some(
        List(
          UpdatePattern("org.awaitility".g, Some("awaitility"), Some(VersionPattern(Some("4."))))
        )
      )
    )
    assertEquals(
      awaitilityUpdates("4.3.0", updatesConfig, latestVersion = "5.0.0"),
      List("4.3.0" -> "4.4.0")
    )
  }

  test("needsAttention: overtaking opt-in still respects allow rules") {
    val updatesConfig = UpdatesConfig(
      allowOvertakingUpdates = awaitilityPatterns,
      allow = Some(List(UpdatePattern("org.example".g, None, None)))
    )
    assertEquals(awaitilityUpdates("4.3.0", updatesConfig), Nil)
  }

  test("needsAttention: overtaking opt-in still respects ignore rules") {
    val updatesConfig = UpdatesConfig(
      allowOvertakingUpdates = awaitilityPatterns,
      ignore = Some(List(UpdatePattern("org.awaitility".g, Some("awaitility"), None)))
    )
    assertEquals(awaitilityUpdates("4.3.0", updatesConfig), Nil)
  }

  test("needsAttention: several lagging versions are discovered together") {
    val versions = List("3.1.6", "4.3.0")
    assertEquals(awaitilityUpdatesForVersions(versions, UpdatesConfig()), Nil)
    assertEquals(
      awaitilityUpdatesForVersions(
        versions,
        UpdatesConfig(allowOvertakingUpdates = awaitilityPatterns),
        includeScala = true
      ),
      List("3.1.6" -> "4.4.0", "4.3.0" -> "4.4.0")
    )
  }

  test("needsAttention: parallel Scala lines require their own overtaking opt-in") {
    val updatesConfig = UpdatesConfig(
      allowOvertakingUpdates = Some(List(UpdatePattern("*".g, None, None)))
    )
    assertEquals(
      awaitilityUpdatesForVersions(List("4.3.0"), updatesConfig, includeScala = true),
      List("2.12.14" -> "2.13.5", "4.3.0" -> "4.4.0")
    )
  }

  test("needsAttention: excluding Scala from a wildcard opt-in keeps its parallel lines") {
    val updatesConfig = UpdatesConfig(
      allowOvertakingUpdates = Some(List(UpdatePattern("*".g, None, None))),
      disallowOvertakingUpdates = Some(List(UpdatePattern("org.scala-lang".g, None, None)))
    )
    assertEquals(
      awaitilityUpdatesForVersions(List("4.3.0"), updatesConfig, includeScala = true),
      List("4.3.0" -> "4.4.0")
    )
  }

  /** Runs `findUpdates` for a repo with a single dependency whose only PR is closed, either by
    * somebody else or by Scala Steward because the update had already been applied.
    */
  private def needsAttentionWithClosedPr(
      repoName: String,
      closedReason: Option[ClosedReason]
  ): Option[Nel[Update]] =
    needsAttentionWithPr(repoName, closedReason, prBaseSha1 = dummyRepoCache.sha1)

  /** Runs `findUpdates` for a repo with a single dependency and one PR for its update. The PR is
    * closed with `closedReason` if given (`Some(None)` means closed by somebody), otherwise it is
    * open and was created at `prBaseSha1`.
    */
  private def needsAttentionWithPr(
      repoName: String,
      closedReason: Option[ClosedReason],
      prBaseSha1: Sha1,
      closed: Boolean = true
  ): Option[Nel[Update]] = {
    val repo = Repo("pruning-test", repoName)
    val dependency = "com.example".g % "thing-a".a % "1.0.0"
    val update = (dependency %> "2.0.0").single
    val repoCache = dummyRepoCache.copy(dependencyInfos =
      List(
        Scope(
          List(DependencyInfo(dependency, List("build.sbt"))),
          List(MavenRepository("public", s"https://$repoName.org/maven/", None, None))
        )
      )
    )
    val data = RepoData(repo, repoCache, RepoConfig.empty)
    val versionsFile =
      config.workspace / s"store/versions/v2/https/$repoName.org/maven/com/example/thing-a/versions.json"
    val versionsContent =
      s"""|{
          |  "updatedAt" : 9999999999999,
          |  "versions" : [
          |    "1.0.0",
          |    "2.0.0"
          |  ]
          |}""".stripMargin
    val url = uri"https://github.com/pruning-test/pull/1"
    val closedPr = PullRequestData[cats.Id](
      url,
      prBaseSha1,
      update,
      PullRequestState.Open,
      PullRequestNumber(1),
      branchFor(update)
    )
    (for {
      initial <- MockState.empty.addFiles(versionsFile -> versionsContent)
      program =
        for {
          _ <- pullRequestRepository.createOrUpdate(repo, closedPr)
          _ <-
            if (closed)
              pullRequestRepository.changeState(repo, url, PullRequestState.Closed, closedReason)
            else MockEff.unit
          found <- pruningAlg.findUpdates(data)
        } yield {
          // the update is found either way, whether it needs attention or not
          assertEquals(found.all.map(u => u: Update), List(update: Update))
          found.needingAttention.map(_.map(_.update))
        }
      result <- program.runA(initial)
    } yield result).unsafeRunSync()
  }

  test("needsAttention: an open PR created at the current base commit is up to date") {
    val obtained =
      needsAttentionWithPr("repo-pr-up-to-date", None, dummyRepoCache.sha1, closed = false)
    assertEquals(obtained, None)
  }

  test("needsAttention: an open PR created at an older base commit needs attention") {
    val olderSha1 = Sha1.unsafeFrom("b2ced5793c2832ada8c14ba5c77e51c4bc9656a9")
    val obtained = needsAttentionWithPr("repo-pr-outdated", None, olderSha1, closed = false)
    val update = ("com.example".g % "thing-a".a % "1.0.0" %> "2.0.0").single
    assertEquals(obtained, Some(Nel.one(update: Update)))
  }

  test("needsAttention: an update whose PR was closed by somebody is not proposed again") {
    assertEquals(needsAttentionWithClosedPr("repo-closed-by-human", None), None)
  }

  test("needsAttention: an update whose PR Steward closed as already applied is proposed again") {
    val obtained =
      needsAttentionWithClosedPr("repo-closed-as-applied", Some(ClosedReason.AlreadyApplied))
    val update = ("com.example".g % "thing-a".a % "1.0.0" %> "2.0.0").single
    assertEquals(obtained, Some(Nel.one(update: Update)))
  }

  test("needsAttention: repo frequency (monthly) with zero frequencySpread") {
    val repo = Repo("pruning-test", "repo6")
    val Right(repoCache) = decode[RepoCache](
      s"""|{
          |  "sha1": "12def27a837ba6dc9e17406cbbe342fba3527c14",
          |  "dependencyInfos" : [
          |    {
          |      "value" : [
          |        {
          |          "dependency" : {
          |            "groupId" : "software.awssdk",
          |            "artifactId" : {
          |              "name" : "s3",
          |              "maybeCrossName" : null
          |            },
          |            "version" : "2.100.0",
          |            "sbtVersion" : null,
          |            "scalaVersion" : null,
          |            "configurations" : null
          |          },
          |          "filesContainingVersion": [
          |            "build.sbt"
          |          ]
          |        }
          |      ],
          |      "resolvers" : [
          |        {
          |          "MavenRepository" : {
          |            "name" : "public",
          |            "location" : "https://foobar.org/maven2/",
          |            "headers" : []
          |          }
          |        }
          |      ]
          |    }
          |  ],
          |  "maybeRepoConfig": {
          |    "pullRequests": {
          |      "frequency": "@monthly",
          |      "frequencySpread": "0 days"
          |    }
          |  }
          |}""".stripMargin
    ): @unchecked
    val pullRequestsFile =
      config.workspace / s"store/pull_requests/v2/github/${repo.toPath}/pull_requests.json"
    val timestampNow = Instant.now().minusSeconds(30).toEpochMilli
    val pullRequestsContent =
      s"""|{
          |  "https://github.com/${repo.toPath}/pull/27" : {
          |    "baseSha1" : "12def27a837ba6dc9e17406cbbe342fba3527c14",
          |    "update" : {
          |      "ForArtifactId" : {
          |        "crossDependency" : [
          |          {
          |            "groupId" : "software.awssdk",
          |            "artifactId" : {
          |              "name" : "s3",
          |              "maybeCrossName" : null
          |            },
          |            "version" : "2.100.0",
          |            "sbtVersion" : null,
          |            "scalaVersion" : null,
          |            "configurations" : null
          |          }
          |        ],
          |        "newerVersions" : [
          |          "2.200.0"
          |        ],
          |        "newerGroupId" : null
          |      }
          |    },
          |    "state" : "open",
          |    "entryCreatedAt" : $timestampNow
          |  }
          |}""".stripMargin
    val versionsFile =
      config.workspace / "store/versions/v2/https/foobar.org/maven2/software/awssdk/s3/versions.json"
    val versionsContent =
      s"""|{
          |  "updatedAt" : 9999999999999,
          |  "versions" : [
          |    "2.100.0",
          |    "2.200.0",
          |    "2.300.0"
          |  ]
          |}
          |""".stripMargin
    val initial = MockState.empty
      .addFiles(pullRequestsFile -> pullRequestsContent, versionsFile -> versionsContent)
      .unsafeRunSync()
    val data = RepoData(repo, repoCache, repoCache.maybeRepoConfig.getOrElse(RepoConfig.empty))
    val state = pruningAlg.findUpdates(data).runS(initial).unsafeRunSync()
    val expected = initial.copy(
      trace = Vector(
        Log(s"Find updates for ${repo.show}"),
        Cmd("read", versionsFile.toString),
        Cmd("read", pullRequestsFile.toString),
        Cmd("read", versionsFile.toString),
        Log("Found 1 update:\n  software.awssdk:s3 : 2.100.0 -> 2.300.0"),
        Log("Ignoring outdated dependency software.awssdk:s3 for 29d 23h 59m"),
        Log(s"${repo.show} is up-to-date")
      )
    )
    assertEquals(state, expected)
  }

  test("needsAttention: allowedHours excluding the current hour") {
    val repo = Repo("pruning-test", "repo7")
    val blockedHour = (LocalDateTime.now(ZoneOffset.UTC).getHour + 12) % 24
    val Right(repoCache) = decode[RepoCache](
      s"""|{
          |  "sha1": "12def27a837ba6dc9e17406cbbe342fba3527c14",
          |  "dependencyInfos" : [
          |    {
          |      "value" : [
          |        {
          |          "dependency" : {
          |            "groupId" : "software.awssdk",
          |            "artifactId" : {
          |              "name" : "s3",
          |              "maybeCrossName" : null
          |            },
          |            "version" : "2.100.0",
          |            "sbtVersion" : null,
          |            "scalaVersion" : null,
          |            "configurations" : null
          |          },
          |          "filesContainingVersion": [
          |            "build.sbt"
          |          ]
          |        }
          |      ],
          |      "resolvers" : [
          |        {
          |          "MavenRepository" : {
          |            "name" : "public",
          |            "location" : "https://foobar.org/maven2/",
          |            "headers" : []
          |          }
          |        }
          |      ]
          |    }
          |  ],
          |  "maybeRepoConfig": {
          |    "pullRequests": {
          |      "allowedHours": "$blockedHour"
          |    }
          |  }
          |}""".stripMargin
    ): @unchecked
    val pullRequestsFile =
      config.workspace / s"store/pull_requests/v2/github/${repo.toPath}/pull_requests.json"
    val pullRequestsContent =
      s"""|{
          |  "https://github.com/${repo.toPath}/pull/27" : {
          |    "baseSha1" : "12def27a837ba6dc9e17406cbbe342fba3527c14",
          |    "update" : {
          |      "ForArtifactId" : {
          |        "crossDependency" : [
          |          {
          |            "groupId" : "software.awssdk",
          |            "artifactId" : {
          |              "name" : "s3",
          |              "maybeCrossName" : null
          |            },
          |            "version" : "2.100.0",
          |            "sbtVersion" : null,
          |            "scalaVersion" : null,
          |            "configurations" : null
          |          }
          |        ],
          |        "newerVersions" : [
          |          "2.200.0"
          |        ],
          |        "newerGroupId" : null
          |      }
          |    },
          |    "state" : "open",
          |    "entryCreatedAt" : 1581969227183
          |  }
          |}""".stripMargin
    val versionsFile =
      config.workspace / "store/versions/v2/https/foobar.org/maven2/software/awssdk/s3/versions.json"
    val versionsContent =
      s"""|{
          |  "updatedAt" : 9999999999999,
          |  "versions" : [
          |    "2.100.0",
          |    "2.200.0",
          |    "2.300.0"
          |  ]
          |}
          |""".stripMargin
    val initial = MockState.empty
      .addFiles(pullRequestsFile -> pullRequestsContent, versionsFile -> versionsContent)
      .unsafeRunSync()
    val data = RepoData(repo, repoCache, repoCache.maybeRepoConfig.getOrElse(RepoConfig.empty))
    val state = pruningAlg.findUpdates(data).runS(initial).unsafeRunSync()
    val expected = initial.copy(
      trace = Vector(
        Log(s"Find updates for ${repo.show}"),
        Cmd("read", versionsFile.toString),
        Cmd("read", pullRequestsFile.toString),
        Cmd("read", versionsFile.toString),
        Log("Found 1 update:\n  software.awssdk:s3 : 2.100.0 -> 2.300.0"),
        Log(
          s"Ignoring outdated dependency software.awssdk:s3 according to allowed hours $blockedHour"
        ),
        Log(s"${repo.show} is up-to-date")
      )
    )
    assertEquals(state, expected)
  }

  test("needsAttention: allowedHours including the current hour") {
    val repo = Repo("pruning-test", "repo8")
    val hourNow = LocalDateTime.now(ZoneOffset.UTC).getHour
    val window = s"${(hourNow + 23) % 24},$hourNow,${(hourNow + 1) % 24}"
    val Right(repoCache) = decode[RepoCache](
      s"""|{
          |  "sha1": "12def27a837ba6dc9e17406cbbe342fba3527c14",
          |  "dependencyInfos" : [
          |    {
          |      "value" : [
          |        {
          |          "dependency" : {
          |            "groupId" : "software.awssdk",
          |            "artifactId" : {
          |              "name" : "s3",
          |              "maybeCrossName" : null
          |            },
          |            "version" : "2.100.0",
          |            "sbtVersion" : null,
          |            "scalaVersion" : null,
          |            "configurations" : null
          |          },
          |          "filesContainingVersion": [
          |            "build.sbt"
          |          ]
          |        }
          |      ],
          |      "resolvers" : [
          |        {
          |          "MavenRepository" : {
          |            "name" : "public",
          |            "location" : "https://foobar.org/maven2/",
          |            "headers" : []
          |          }
          |        }
          |      ]
          |    }
          |  ],
          |  "maybeRepoConfig": {
          |    "pullRequests": {
          |      "allowedHours": "$window"
          |    }
          |  }
          |}""".stripMargin
    ): @unchecked
    val pullRequestsFile =
      config.workspace / s"store/pull_requests/v2/github/${repo.toPath}/pull_requests.json"
    val pullRequestsContent =
      s"""|{
          |  "https://github.com/${repo.toPath}/pull/27" : {
          |    "baseSha1" : "12def27a837ba6dc9e17406cbbe342fba3527c14",
          |    "update" : {
          |      "ForArtifactId" : {
          |        "crossDependency" : [
          |          {
          |            "groupId" : "software.awssdk",
          |            "artifactId" : {
          |              "name" : "s3",
          |              "maybeCrossName" : null
          |            },
          |            "version" : "2.100.0",
          |            "sbtVersion" : null,
          |            "scalaVersion" : null,
          |            "configurations" : null
          |          }
          |        ],
          |        "newerVersions" : [
          |          "2.200.0"
          |        ],
          |        "newerGroupId" : null
          |      }
          |    },
          |    "state" : "open",
          |    "entryCreatedAt" : 1581969227183
          |  }
          |}""".stripMargin
    val versionsFile =
      config.workspace / "store/versions/v2/https/foobar.org/maven2/software/awssdk/s3/versions.json"
    val versionsContent =
      s"""|{
          |  "updatedAt" : 9999999999999,
          |  "versions" : [
          |    "2.100.0",
          |    "2.200.0",
          |    "2.300.0"
          |  ]
          |}
          |""".stripMargin
    val initial = MockState.empty
      .addFiles(pullRequestsFile -> pullRequestsContent, versionsFile -> versionsContent)
      .unsafeRunSync()
    val data = RepoData(repo, repoCache, repoCache.maybeRepoConfig.getOrElse(RepoConfig.empty))
    val state = pruningAlg.findUpdates(data).runS(initial).unsafeRunSync()
    val expected = initial.copy(
      trace = Vector(
        Log(s"Find updates for ${repo.show}"),
        Cmd("read", versionsFile.toString),
        Cmd("read", pullRequestsFile.toString),
        Cmd("read", versionsFile.toString),
        Log("Found 1 update:\n  software.awssdk:s3 : 2.100.0 -> 2.300.0"),
        Log(
          s"${repo.show} is outdated:\n  new version: software.awssdk:s3 : 2.100.0 -> 2.300.0"
        )
      )
    )
    assertEquals(state, expected)
  }

  test("needsAttention: group-specific frequency (monthly) vs repo frequency (asap)") {
    val repo = Repo("pruning-test", "repo3")
    val Right(repoCache) = decode[RepoCache](
      s"""|{
          |  "sha1": "12def27a837ba6dc9e17406cbbe342fba3527c14",
          |  "dependencyInfos" : [
          |    {
          |      "value" : [
          |        {
          |          "dependency" : {
          |            "groupId" : "software.awssdk",
          |            "artifactId" : {
          |              "name" : "s3",
          |              "maybeCrossName" : null
          |            },
          |            "version" : "2.100.0",
          |            "sbtVersion" : null,
          |            "scalaVersion" : null,
          |            "configurations" : null
          |          },
          |          "filesContainingVersion": [
          |            "build.sbt"
          |          ]
          |        }
          |      ],
          |      "resolvers" : [
          |        {
          |          "MavenRepository" : {
          |            "name" : "public",
          |            "location" : "https://foobar.org/maven2/",
          |            "headers" : []
          |          }
          |        }
          |      ]
          |    }
          |  ],
          |  "maybeRepoConfig": {
          |    "dependencyOverrides": [
          |      {
          |        "dependency": { "groupId": "software.awssdk" },
          |        "pullRequests": { "frequency": "@monthly" }
          |      }
          |    ],
          |    "pullRequests": {
          |      "frequency": "@asap"
          |    }
          |  }
          |}""".stripMargin
    ): @unchecked
    val pullRequestsFile =
      config.workspace / s"store/pull_requests/v2/github/${repo.toPath}/pull_requests.json"
    val timestampNow = Instant.now().toEpochMilli
    val pullRequestsContent =
      s"""|{
          |  "https://github.com/${repo.toPath}/pull/27" : {
          |    "baseSha1" : "12def27a837ba6dc9e17406cbbe342fba3527c14",
          |    "update" : {
          |      "ForArtifactId" : {
          |        "crossDependency" : [
          |          {
          |            "groupId" : "software.awssdk",
          |            "artifactId" : {
          |              "name" : "s3",
          |              "maybeCrossName" : null
          |            },
          |            "version" : "2.100.0",
          |            "sbtVersion" : null,
          |            "scalaVersion" : null,
          |            "configurations" : null
          |          }
          |        ],
          |        "newerVersions" : [
          |          "2.200.0"
          |        ],
          |        "newerGroupId" : null
          |      }
          |    },
          |    "state" : "open",
          |    "entryCreatedAt" : $timestampNow
          |  }
          |}""".stripMargin
    val versionsFile =
      config.workspace / "store/versions/v2/https/foobar.org/maven2/software/awssdk/s3/versions.json"
    val versionsContent =
      s"""|{
          |  "updatedAt" : 9999999999999,
          |  "versions" : [
          |    "2.100.0",
          |    "2.200.0",
          |    "2.300.0"
          |  ]
          |}
          |""".stripMargin
    val initial = MockState.empty
      .addFiles(pullRequestsFile -> pullRequestsContent, versionsFile -> versionsContent)
      .unsafeRunSync()
    val data = RepoData(repo, repoCache, repoCache.maybeRepoConfig.getOrElse(RepoConfig.empty))
    val state = pruningAlg.findUpdates(data).runS(initial).unsafeRunSync()
    val expected = initial.copy(
      trace = Vector(
        Log(s"Find updates for ${repo.show}"),
        Cmd("read", versionsFile.toString),
        Cmd("read", pullRequestsFile.toString),
        Cmd("read", versionsFile.toString),
        Log("Found 1 update:\n  software.awssdk:s3 : 2.100.0 -> 2.300.0"),
        Log("Ignoring outdated dependency software.awssdk:s3 for 30d 21h 59m"),
        Log(s"${repo.show} is up-to-date")
      )
    )
    assertEquals(state, expected)
  }

  test("needsAttention: group-specific frequency (asap) vs repo frequency (monthly)") {
    val repo = Repo("pruning-test", "repo3")
    val Right(repoCache) = decode[RepoCache](
      s"""|{
          |  "sha1": "12def27a837ba6dc9e17406cbbe342fba3527c14",
          |  "dependencyInfos" : [
          |    {
          |      "value" : [
          |        {
          |          "dependency" : {
          |            "groupId" : "software.awssdk",
          |            "artifactId" : {
          |              "name" : "s3",
          |              "maybeCrossName" : null
          |            },
          |            "version" : "2.100.0",
          |            "sbtVersion" : null,
          |            "scalaVersion" : null,
          |            "configurations" : null
          |          },
          |          "filesContainingVersion": [
          |            "build.sbt"
          |          ]
          |        }
          |      ],
          |      "resolvers" : [
          |        {
          |          "MavenRepository" : {
          |            "name" : "public",
          |            "location" : "https://foobar.org/maven2/",
          |            "headers" : []
          |          }
          |        }
          |      ]
          |    }
          |  ],
          |  "maybeRepoConfig": {
          |    "dependencyOverrides": [
          |      {
          |        "dependency": { "groupId": "software.awssdk" },
          |        "pullRequests": { "frequency": "@asap" }
          |      }
          |    ],
          |    "pullRequests": {
          |      "frequency": "@monthly"
          |    }
          |  }
          |}""".stripMargin
    ): @unchecked
    val pullRequestsFile =
      config.workspace / s"store/pull_requests/v2/github/${repo.toPath}/pull_requests.json"
    val pullRequestsContent =
      s"""|{
          |  "https://github.com/${repo.toPath}/pull/27" : {
          |    "baseSha1" : "12def27a837ba6dc9e17406cbbe342fba3527c14",
          |    "update" : {
          |      "Single" : {
          |        "crossDependency" : [
          |          {
          |            "groupId" : "software.awssdk",
          |            "artifactId" : {
          |              "name" : "s3",
          |              "maybeCrossName" : null
          |            },
          |            "version" : "2.100.0",
          |            "sbtVersion" : null,
          |            "scalaVersion" : null,
          |            "configurations" : null
          |          }
          |        ],
          |        "newerVersions" : [
          |          "2.200.0"
          |        ],
          |        "newerGroupId" : null
          |      }
          |    },
          |    "state" : "open",
          |    "entryCreatedAt" : 1581969227183
          |  }
          |}""".stripMargin
    val versionsFile =
      config.workspace / "store/versions/v2/https/foobar.org/maven2/software/awssdk/s3/versions.json"
    val versionsContent =
      s"""|{
          |  "updatedAt" : 9999999999999,
          |  "versions" : [
          |    "2.100.0",
          |    "2.200.0",
          |    "2.300.0"
          |  ]
          |}
          |""".stripMargin
    val initial = MockState.empty
      .addFiles(pullRequestsFile -> pullRequestsContent, versionsFile -> versionsContent)
      .unsafeRunSync()
    val data = RepoData(repo, repoCache, repoCache.maybeRepoConfig.getOrElse(RepoConfig.empty))
    val state = pruningAlg.findUpdates(data).runS(initial).unsafeRunSync()
    val expected = initial.copy(
      trace = Vector(
        Log(s"Find updates for ${repo.show}"),
        Cmd("read", versionsFile.toString),
        Cmd("read", versionsFile.toString),
        Log("Found 1 update:\n  software.awssdk:s3 : 2.100.0 -> 2.300.0"),
        Log(
          "pruning-test/repo3 is outdated:\n  new version: software.awssdk:s3 : 2.100.0 -> 2.300.0"
        )
      )
    )
    assertEquals(state, expected)
  }

  test("needsAttention: dependency can have artifactId and version") {
    val repo = Repo("pruning-test", "repo3")
    val Right(repoCache) = decode[RepoCache](
      s"""|{
          |  "sha1": "12def27a837ba6dc9e17406cbbe342fba3527c14",
          |  "dependencyInfos" : [
          |    {
          |      "value" : [
          |        {
          |          "dependency" : {
          |            "groupId" : "software.awssdk",
          |            "artifactId" : {
          |              "name" : "s3",
          |              "maybeCrossName" : null
          |            },
          |            "version" : "2.100.0",
          |            "sbtVersion" : null,
          |            "scalaVersion" : null,
          |            "configurations" : null
          |          },
          |          "filesContainingVersion": [
          |            "build.sbt"
          |          ]
          |        }
          |      ],
          |      "resolvers" : [
          |        {
          |          "MavenRepository" : {
          |            "name" : "public",
          |            "location" : "https://foobar.org/maven2/",
          |            "headers" : []
          |          }
          |        }
          |      ]
          |    }
          |  ],
          |  "maybeRepoConfig": {
          |    "dependencyOverrides": [
          |      {
          |        "dependency": { "groupId": "software.awssdk", "artifactId": "ignored", "version": "2." },
          |        "pullRequests": { "frequency": "30 days" }
          |      },
          |      {
          |        "dependency": { "groupId": "software.awssdk", "artifactId": "s3", "version": "1." },
          |        "pullRequests": { "frequency": "4 days" }
          |      }
          |    ],
          |    "pullRequests": {
          |      "frequency": "@asap"
          |    }
          |  }
          |}""".stripMargin
    ): @unchecked
    val timestampNow = Instant.now().toEpochMilli
    val pullRequestsFile =
      config.workspace / s"store/pull_requests/v2/github/${repo.toPath}/pull_requests.json"
    val pullRequestsContent =
      s"""|{
          |  "https://github.com/${repo.toPath}/pull/27" : {
          |    "baseSha1" : "12def27a837ba6dc9e17406cbbe342fba3527c14",
          |    "update" : {
          |      "Single" : {
          |        "crossDependency" : [
          |          {
          |            "groupId" : "software.awssdk",
          |            "artifactId" : {
          |              "name" : "s3",
          |              "maybeCrossName" : null
          |            },
          |            "version" : "2.100.0",
          |            "sbtVersion" : null,
          |            "scalaVersion" : null,
          |            "configurations" : null
          |          }
          |        ],
          |        "newerVersions" : [
          |          "2.200.0"
          |        ],
          |        "newerGroupId" : null
          |      }
          |    },
          |    "state" : "open",
          |    "entryCreatedAt" : $timestampNow
          |  }
          |}""".stripMargin
    val versionsFile =
      config.workspace / "store/versions/v2/https/foobar.org/maven2/software/awssdk/s3/versions.json"
    val versionsContent =
      s"""|{
          |  "updatedAt" : 9999999999999,
          |  "versions" : [
          |    "2.100.0",
          |    "2.200.0",
          |    "2.300.0"
          |  ]
          |}
          |""".stripMargin
    val initial = MockState.empty
      .addFiles(pullRequestsFile -> pullRequestsContent, versionsFile -> versionsContent)
      .unsafeRunSync()
    val data = RepoData(repo, repoCache, repoCache.maybeRepoConfig.getOrElse(RepoConfig.empty))
    val state = pruningAlg.findUpdates(data).runS(initial).unsafeRunSync()
    val expected = initial.copy(
      trace = Vector(
        Log(s"Find updates for ${repo.show}"),
        Cmd("read", versionsFile.toString),
        Cmd("read", versionsFile.toString),
        Log("Found 1 update:\n  software.awssdk:s3 : 2.100.0 -> 2.300.0"),
        Log(
          s"${repo.show} is outdated:\n  new version: software.awssdk:s3 : 2.100.0 -> 2.300.0"
        )
      )
    )
    assertEquals(state, expected)
  }
}

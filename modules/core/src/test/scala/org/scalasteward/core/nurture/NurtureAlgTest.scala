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

package org.scalasteward.core.nurture

import better.files.File
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.NonNegInt
import io.circe.Json
import io.circe.literal.*
import munit.CatsEffectSuite
import org.http4s.circe.*
import org.http4s.dsl.Http4sDsl
import org.http4s.syntax.literals.*
import org.http4s.{HttpApp, Request, Response}
import org.scalasteward.core.TestInstances.*
import org.scalasteward.core.TestSyntax.*
import org.scalasteward.core.coursier.{CoursierAlg, DependencyMetadata}
import org.scalasteward.core.data.{
  Dependency,
  DependencyInfo,
  GroupId,
  ProcessResult,
  Repo,
  RepoData,
  Resolver,
  Update,
  UpdateData
}
import org.scalasteward.core.forge.ForgeApiAlg
import org.scalasteward.core.edit.EditAttempt.UpdateEdit
import org.scalasteward.core.forge.data.{NewPullRequestData, PullRequestNumber}
import org.scalasteward.core.git.{Branch, Commit, CommitMsg, Sha1}
import org.scalasteward.core.mock.MockContext.context
import org.scalasteward.core.mock.MockState.TraceEntry.{Cmd, Log}
import org.scalasteward.core.mock.MockForgeApiAlg.{MockForgeState, RepoState}
import org.scalasteward.core.mock.{
  GitHubAuth,
  MockConfig,
  MockEff,
  MockEffOps,
  MockForgeApiAlg,
  MockState
}
import org.scalasteward.core.repoconfig.{
  ArtifactPattern,
  PullRequestGroup,
  PullRequestUpdateFilter,
  PullRequestUpdateStrategy,
  PullRequestsConfig,
  RepoConfig,
  UpdatePattern,
  UpdatesConfig,
  VulnerabilityCheckConfig
}
import org.scalasteward.core.util.Nel
import org.scalasteward.core.vulnerability.{
  ArtifactVulnerabilities,
  ClearOsvCache,
  RemainingVulnerability,
  Vulnerability
}

class NurtureAlgTest extends CatsEffectSuite with Http4sDsl[MockEff] with ClearOsvCache {
  test("preparePullRequest") {
    val nurtureAlg = context.nurtureAlg
    val repo = Repo("scala-steward-org", "scala-steward")
    val dependency = "org.typelevel".g % ("cats-effect", "cats-effect_2.13").a % "3.3.0"
    val repoCache = dummyRepoCache.copy(dependencyInfos =
      List(List(DependencyInfo(dependency, Nil)).withMavenCentral)
    )
    val repoData = RepoData(
      repo,
      repoCache,
      RepoConfig(assignees = List("foo").some, reviewers = List("bar").some)
    )
    val fork = Repo("scala-steward", "scala-steward")
    val update = (dependency %> "3.4.0").single
    val baseBranch = Branch("main")
    val updateBranch = Branch("update/cats-effect-3.4.0")
    val updateData = UpdateData(repoData, fork, update, baseBranch, dummySha1, updateBranch)
    val edits = List(UpdateEdit(update, Commit(dummySha1)))
    val state = MockState.empty.copy(clientResponses = GitHubAuth.api(List.empty) <+> HttpApp {
      case HEAD -> Root / "typelevel" / "cats-effect"                                 => Ok()
      case HEAD -> Root / "typelevel" / "cats-effect" / "releases" / "tag" / "v3.4.0" => Ok()
      case HEAD -> Root / "typelevel" / "cats-effect" / "compare" / "v3.3.0...v3.4.0" => Ok()
      case _                                                                          => NotFound()
    })
    val obtained = nurtureAlg.preparePullRequest(updateData, edits).runA(state)
    val expected = NewPullRequestData(
      title = "Update cats-effect to 3.4.0",
      body =
        raw"""## About this PR
             |📦 Updates [org.typelevel:cats-effect](https://github.com/typelevel/cats-effect) from `3.3.0` to `3.4.0`
             |
             |📜 [GitHub Release Notes](https://github.com/typelevel/cats-effect/releases/tag/v3.4.0) - [Version Diff](https://github.com/typelevel/cats-effect/compare/v3.3.0...v3.4.0)
             |
             |## Usage
             |✅ **Please merge!**
             |
             |I'll automatically update this PR to resolve conflicts as long as you don't change it yourself.
             |
             |If you'd like to skip this version, you can just close this PR. If you have any feedback, just mention me in the comments below.
             |
             |Configure Scala Steward for your repository with a [`.scala-steward.conf`](https://github.com/scala-steward-org/scala-steward/blob/${org.scalasteward.core.BuildInfo.gitHeadCommit}/docs/repo-specific-configuration.md) file.
             |
             |_Have a fantastic day writing Scala!_
             |
             |<details>
             |<summary>⚙ Adjust future updates</summary>
             |
             |Add this to your `.scala-steward.conf` file to ignore future updates of this dependency:
             |```
             |updates.ignore = [ { groupId = "org.typelevel", artifactId = "cats-effect" } ]
             |```
             |Or, add this to slow down future updates of this dependency:
             |```
             |dependencyOverrides = [{
             |  pullRequests = { frequency = "30 days" },
             |  dependency = { groupId = "org.typelevel", artifactId = "cats-effect" }
             |}]
             |```
             |</details>
             |
             |<sup>
             |labels: library-update, early-semver-minor, semver-spec-minor, version-scheme:early-semver, commit-count:1
             |</sup>
             |
             |<!-- scala-steward = {
             |  "Update" : {
             |    "ForArtifactId" : {
             |      "crossDependency" : [
             |        {
             |          "groupId" : "org.typelevel",
             |          "artifactId" : {
             |            "name" : "cats-effect",
             |            "maybeCrossName" : "cats-effect_2.13"
             |          },
             |          "version" : "3.3.0",
             |          "sbtVersion" : null,
             |          "scalaVersion" : null,
             |          "configurations" : null
             |        }
             |      ],
             |      "newerVersions" : [
             |        "3.4.0"
             |      ],
             |      "newerGroupId" : null,
             |      "newerArtifactId" : null
             |    }
             |  },
             |  "Labels" : [
             |    "library-update",
             |    "early-semver-minor",
             |    "semver-spec-minor",
             |    "version-scheme:early-semver",
             |    "commit-count:1"
             |  ]
             |} -->""".stripMargin.trim,
      head = "scala-steward:update/cats-effect-3.4.0",
      base = baseBranch,
      labels = List(
        "library-update",
        "early-semver-minor",
        "semver-spec-minor",
        "version-scheme:early-semver",
        "commit-count:1"
      ),
      assignees = List("foo"),
      reviewers = List("bar")
    )
    assertIO(obtained, expected)
  }

  test("preparePullRequest links the original artifact to the migrated release") {
    val repo = Repo("owner", "project")
    val current = "old.group".g % ("old-core", "old-core_2.13").a % "1.0.0"
    val next = "new.group".g % ("new-core", "new-core_2.13").a % "2.0.0"
    val update = (current %> "2.0.0").single.migration("new.group".g.some, "new-core".some)
    val repoData = RepoData(repo, dummyRepoCache, RepoConfig.empty)
    val data = UpdateData(repoData, repo, update, master, dummySha1, Branch("update/old-core"))
    val edits = List(UpdateEdit(update, Commit(dummySha1)))
    val alg = nurtureAlgWithMetadata { dependency =>
      if (dependency == next)
        DependencyMetadata.empty.copy(scmUrl = uri"https://github.com/owner/new-core".some)
      else DependencyMetadata.empty
    }
    val state = MockState.empty.copy(clientResponses = GitHubAuth.api(List.empty) <+> HttpApp {
      case HEAD -> Root / "owner" / "new-core"                                 => Ok()
      case HEAD -> Root / "owner" / "new-core" / "releases" / "tag" / "v2.0.0" => Ok()
      case _                                                                   => NotFound()
    })

    alg.preparePullRequest(data, edits).runA(state).map { pr =>
      assert(pr.body.contains("[old.group:old-core](https://github.com/owner/new-core)"))
      assert(pr.body.contains("https://github.com/owner/new-core/releases/tag/v2.0.0"))
    }
  }

  test("preparePullRequest should not set labels if ForgeConfig.addLabels = false") {
    def findLabelLine(L: Array[String]) =
      L.zipWithIndex.find(_._1.contains("labels: ")).map(x => L(x._2)).getOrElse("")

    val config =
      MockConfig.config.copy(forgeCfg = MockConfig.config.forgeCfg.copy(addLabels = false))
    val nurtureAlg = context(config).nurtureAlg
    val repo = Repo("scala-steward-org", "scala-steward")
    val dependency = "org.typelevel".g % ("cats-effect", "cats-effect_2.13").a % "3.3.0"
    val repoCache = dummyRepoCache.copy(dependencyInfos =
      List(List(DependencyInfo(dependency, Nil)).withMavenCentral)
    )
    val repoData = RepoData(
      repo,
      repoCache,
      RepoConfig(assignees = List("foo").some, reviewers = List("bar").some)
    )
    val fork = Repo("scala-steward", "scala-steward")
    val update = (dependency %> "3.4.0").single
    val baseBranch = Branch("main")
    val updateBranch = Branch("update/cats-effect-3.4.0")
    val updateData = UpdateData(repoData, fork, update, baseBranch, dummySha1, updateBranch)
    val edits = List(UpdateEdit(update, Commit(dummySha1)))
    val state = MockState.empty.copy(clientResponses = HttpApp {
      case HEAD -> Root / "typelevel" / "cats-effect"                                 => Ok()
      case HEAD -> Root / "typelevel" / "cats-effect" / "releases" / "tag" / "v3.4.0" => Ok()
      case HEAD -> Root / "typelevel" / "cats-effect" / "compare" / "v3.3.0...v3.4.0" => Ok()
      case _                                                                          => NotFound()
    })
    nurtureAlg.preparePullRequest(updateData, edits).runA(state).map { obtained =>
      assert(obtained.labels.isEmpty)
      val labelLine = findLabelLine(obtained.body.split("\n"))
      assertEquals(
        labelLine,
        "labels: library-update, early-semver-minor, semver-spec-minor, version-scheme:early-semver, commit-count:1"
      )
    }
  }

  test(
    "preparePullRequest should set custom labels if PullRequestsConfig.customLabels is provided"
  ) {
    def findLabelLine(L: Array[String]) =
      L.zipWithIndex.find(_._1.contains("labels: ")).map(x => L(x._2)).getOrElse("")

    val nurtureAlg = context.nurtureAlg
    val dependency = "org.typelevel".g % ("cats-effect", "cats-effect_2.13").a % "3.3.0"
    val customLabels = List("custom-label-1", "custom-label-2")
    val repoData =
      RepoData(
        repo = Repo("scala-steward-org", "scala-steward"),
        cache = dummyRepoCache,
        config =
          RepoConfig(pullRequests = PullRequestsConfig(customLabels = customLabels.some).some)
      )
    val update = (dependency %> "3.4.0").single
    val baseBranch = Branch("main")
    val updateBranch = Branch("update/cats-effect-3.4.0")
    val updateData =
      UpdateData(repoData, repoData.repo, update, baseBranch, dummySha1, updateBranch)
    val edits = List(UpdateEdit(update, Commit(dummySha1)))
    val state = MockState.empty.copy(clientResponses = HttpApp {
      case HEAD -> Root / "typelevel" / "cats-effect"                                 => Ok()
      case HEAD -> Root / "typelevel" / "cats-effect" / "releases" / "tag" / "v3.4.0" => Ok()
      case HEAD -> Root / "typelevel" / "cats-effect" / "compare" / "v3.3.0...v3.4.0" => Ok()
      case _                                                                          => NotFound()
    })
    nurtureAlg.preparePullRequest(updateData, edits).runA(state).map { obtained =>
      assertEquals(
        obtained.labels,
        customLabels ++ List(
          "library-update",
          "early-semver-minor",
          "semver-spec-minor",
          "commit-count:1"
        )
      )

      val labelLine = findLabelLine(obtained.body.split("\n"))

      assertEquals(
        labelLine,
        "labels: custom-label-1, custom-label-2, library-update, early-semver-minor, semver-spec-minor, commit-count:1"
      )
    }
  }

  test("applyNewUpdate: grouped update of artifacts sharing a version val") {
    val repo = Repo("nurture-alg", "grouped-new")
    val repoDir = context.workspaceAlg.repoDir(repo).unsafeRunSync()
    val data = circeUpdateData(repo)
    val initial = MockState.empty.copy(
      execCommands = true,
      commandOutputs = Map(gitPush(repoDir, data.updateBranch) -> Right(List.empty)),
      clientResponses = circeForgeApi(number = 1347)
    )
    for {
      state0 <- initial.initGitRepo(repoDir, repoDir / "build.sbt" -> circeBuildSbt)
      stateAndResult <- context.nurtureAlg.applyNewUpdate(data).runSA(state0)
    } yield {
      val (state, result) = stateAndResult
      assertEquals(result, ProcessResult.Created(PullRequestNumber(1347)))
      val commit = Cmd.gitCommit(repoDir, "Update circe-core, circe-parser to 0.14.4")
      assertEquals(state.trace.count(_ == commit), 1)
      assertEquals(unableToBumpWarnings(state), Vector.empty)
    }
  }

  test("resetAndApplyAgain: grouped update of artifacts sharing a version val") {
    val repo = Repo("nurture-alg", "grouped-existing")
    val repoDir = context.workspaceAlg.repoDir(repo).unsafeRunSync()
    val data = circeUpdateData(repo)
    val initial = MockState.empty.copy(
      execCommands = true,
      commandOutputs = Map(gitPush(repoDir, data.updateBranch) -> Right(List.empty)),
      clientResponses = circeForgeApi(number = 42)
    )
    for {
      state0 <- initial.initGitRepo(repoDir, repoDir / "build.sbt" -> circeBuildSbt)
      state1 <- context.gitAlg.createBranch(repo, data.updateBranch).runS(state0)
      stateAndResult <- context.nurtureAlg
        .resetAndApplyAgain(PullRequestNumber(42), data)
        .runSA(state1)
    } yield {
      val (state, result) = stateAndResult
      assertEquals(result, ProcessResult.Updated)
      assertEquals(
        state.files.get(repoDir / "build.sbt"),
        Some(circeBuildSbt.replace("0.13.0", "0.14.4"))
      )
      assertEquals(unableToBumpWarnings(state), Vector.empty)
    }
  }

  private def catchUpNurtureAlg: NurtureAlg[MockEff] =
    nurtureAlgWithMetadata(_ => DependencyMetadata.empty)

  private def nurtureAlgWithMetadata(
      metadata: Dependency => DependencyMetadata
  ): NurtureAlg[MockEff] = {
    import context.{
      editAlg,
      forgeRepoAlg,
      gitAlg,
      logger,
      osvCache,
      updateInfoUrlFinder,
      urlChecker
    }
    implicit val testVulnerabilityCheckAlg
        : org.scalasteward.core.vulnerability.VulnerabilityCheckAlg[MockEff] =
      context.vulnerabilityCheckAlg
    implicit val coursierAlg: CoursierAlg[MockEff] = new CoursierAlg[MockEff] {
      override def getMetadata(
          dependency: Dependency,
          resolvers: List[Resolver]
      ): MockEff[DependencyMetadata] = metadata(dependency).pure[MockEff]

      override def getVersions(
          dependency: Dependency,
          resolver: Resolver
      ): MockEff[List[org.scalasteward.core.data.Version]] =
        List.empty[org.scalasteward.core.data.Version].pure[MockEff]
    }
    implicit val forgeApiAlg: ForgeApiAlg[MockEff] = MockForgeApiAlg.mockApiAlg
    implicit val pullRequestService: PullRequestService[MockEff] =
      new PullRequestService(context.pullRequestRepository, forgeApiAlg)
    new NurtureAlg[MockEff](MockConfig.config.forgeCfg)
  }

  test("artifacts sharing a version stay in one PR when only one of them may overtake") {
    val repo = Repo("nurture-alg", "shared-version")
    val repoDir = context.workspaceAlg.repoDir(repo).unsafeRunSync()
    val file = repoDir / "build.sbt"
    val content =
      """val exampleVersion = "1.0.0"
        |libraryDependencies ++= Seq(
        |  "org.example" % "core" % exampleVersion,
        |  "org.example" % "http" % exampleVersion
        |)""".stripMargin
    val dependencies = List("core", "http").map(artifact => "org.example".g % artifact.a % "1.0.0")
    val cache = dummyRepoCache.copy(dependencyInfos =
      List(dependencies.map(DependencyInfo(_, List("build.sbt"))).withMavenCentral)
    )
    val allowHttp = UpdatePattern("org.example".g, Some("http"), None)
    val repoConfig =
      RepoConfig(updates = Some(UpdatesConfig(allowOvertakingUpdates = Some(List(allowHttp)))))
    val data = RepoData(repo, cache, repoConfig)
    val updates = dependencies.map(dependency => (dependency %> "2.0.0").single)
    val branch = Branch("update/example-2.0.0-from-1.0.0")
    val alg = catchUpNurtureAlg
    val grouped = alg.groupUpdates(data, Nel.fromListUnsafe(updates))
    val initial = MockState.empty.copy(
      execCommands = true,
      // Also accept the branches of split PRs, so that splitting fails on the assertions below.
      commandOutputs =
        List(branch, Branch("update/example-2.0.0"), Branch("update/http-2.0.0-from-1.0.0"))
          .map(branch => gitPush(repoDir, branch) -> Right(List.empty[String]))
          .toMap,
      forgeState = MockForgeState(Map(repo -> RepoState()))
    )

    for {
      state0 <- initial.initGitRepo(repoDir, file -> content)
      state1 <- alg.updateDependencies(data, repo, master, grouped).runS(state0)
      _ = assertEquals(grouped.size, 1)
      _ = assertEquals(
        state1.forgeState.repos(repo).prs.values.map(_.initialData.head).toList,
        List(s"${repo.owner}:${branch.name}")
      )
      branchState <- context.gitAlg.checkoutBranch(repo, branch).runS(state1)
    } yield assertEquals(branchState.files.get(file), Some(content.replace("1.0.0", "2.0.0")))
  }

  test("groupUpdates honors configured grouping for several lagging versions") {
    val dependencies = List("3.1.6", "4.3.0", "4.4.0")
      .map("org.awaitility".g % "awaitility".a % _)
    val updates = dependencies.take(2).map(dependency => (dependency %> "4.4.0").single)
    val cache = dummyRepoCache.copy(dependencyInfos =
      List(dependencies.map(DependencyInfo(_, List("build.sbt"))).withMavenCentral)
    )
    val group = PullRequestGroup(
      "awaitility",
      None,
      Nel.one(
        PullRequestUpdateFilter(group = Some("org.awaitility"))
          .getOrElse(fail("Invalid group filter"))
      )
    )
    val data = RepoData(
      Repo("nurture-alg", "configured-group"),
      cache,
      RepoConfig(pullRequests = Some(PullRequestsConfig(grouping = Some(List(group)))))
    )
    assertEquals(
      catchUpNurtureAlg.groupUpdates(data, Nel.fromListUnsafe(updates)),
      List(Update.Grouped("awaitility", None, updates))
    )
  }

  for {
    target <- List("4.4.0", "4.5.0")
    strategy <- List(PullRequestUpdateStrategy.OnConflicts, PullRequestUpdateStrategy.Always)
  } test(s"catch-up PRs stay independent for target $target with $strategy") {
    val repo = Repo("nurture-alg", s"awaitility-$target-$strategy")
    val repoDir = context.workspaceAlg.repoDir(repo).unsafeRunSync()
    val versions = List("3.1.6", "4.3.0", "4.4.0")
    val dependencies = versions.map("org.awaitility".g % "awaitility".a % _)
    val files = versions.zipWithIndex.map { case (version, index) =>
      repoDir / s"sample-$index/build.sbt" ->
        s"""libraryDependencies += "org.awaitility" % "awaitility" % "$version" % Test"""
    }
    val cache = dummyRepoCache.copy(dependencyInfos = dependencies.zipWithIndex.map {
      case (dependency, index) =>
        List(DependencyInfo(dependency, List(s"sample-$index/build.sbt"))).withMavenCentral
    })
    val repoConfig = RepoConfig(
      updates = Some(
        UpdatesConfig(
          allowOvertakingUpdates = Some(List(UpdatePattern("org.awaitility".g, None, None)))
        )
      ),
      updatePullRequests = Some(strategy)
    )
    val data = RepoData(repo, cache, repoConfig)
    val updates =
      dependencies.filter(_.version < target.v).map(dependency => (dependency %> target).single)
    val expectedBranches =
      updates.map(update => Branch(s"update/awaitility-$target-from-${update.currentVersion}"))
    val alg = catchUpNurtureAlg
    val grouped = alg.groupUpdates(data, Nel.fromListUnsafe(updates))
    val initial = MockState.empty.copy(
      execCommands = true,
      commandOutputs =
        expectedBranches.map(branch => gitPush(repoDir, branch) -> Right(List.empty[String])).toMap,
      forgeState = MockForgeState(Map(repo -> RepoState()))
    )

    for {
      state0 <- initial.initGitRepo(repoDir, files*)
      state1 <- alg.updateDependencies(data, repo, master, grouped).runS(state0)
      state2 <- alg.updateDependencies(data, repo, master, grouped).runS(state1)
      _ = assertEquals(state2.forgeState.repos(repo).prs.size, updates.size)
      _ = assertEquals(
        state2.forgeState.repos(repo).prs.values.map(_.initialData.head).toSet,
        expectedBranches.map(branch => s"${repo.owner}:${branch.name}").toSet
      )
      _ <- updates.zip(expectedBranches).zipWithIndex.traverse_ {
        case ((update, branch), changedIndex) =>
          for {
            pr <- context.pullRequestRepository
              .findLatestPullRequest(repo, update.crossDependency, update.nextVersion)
              .runA(state2)
            _ = assertEquals(pr.flatMap(_.updateBranch), Some(branch))
            branchState <- context.gitAlg.checkoutBranch(repo, branch).runS(state2)
            _ = files.zipWithIndex.foreach { case ((file, content), index) =>
              val expected =
                if (index == changedIndex) content.replace(versions(index), target) else content
              assertEquals(branchState.files.get(file), Some(expected))
            }
          } yield ()
      }
      state3 <- context.gitAlg.checkoutBranch(repo, master).runS(state2)
      firstPr <- context.pullRequestRepository
        .findLatestPullRequest(repo, updates.head.crossDependency, updates.head.nextVersion)
        .runA(state3)
      state4 <- MockForgeApiAlg.mockApiAlg
        .closePullRequest(repo, firstPr.flatMap(_.number).get)
        .runS(state3)
      state5 <- alg.updateDependencies(data, repo, master, grouped).runS(state4)
    } yield {
      assertEquals(state5.forgeState.repos(repo).prs.size, updates.size)
      assertEquals(
        state5.trace.collect {
          case Log((_, message)) if message.startsWith("PR ") && message.endsWith(" is closed") =>
            message
        }.size,
        1
      )
      assertEquals(unableToBumpWarnings(state5), Vector.empty)
    }
  }

  test("catch-up PR branches stay stable when another use catches up") {
    val repo = Repo("nurture-alg", "awaitility-stable-branches")
    val repoDir = context.workspaceAlg.repoDir(repo).unsafeRunSync()
    val awaitility = "org.awaitility".g % "awaitility".a
    val files = List("4.3.0", "4.4.0").zipWithIndex.map { case (version, index) =>
      repoDir / s"sample-$index/build.sbt" ->
        s"""libraryDependencies += "org.awaitility" % "awaitility" % "$version" % Test"""
    }
    def data(sample0Version: String): RepoData = {
      val versions = List(sample0Version, "4.4.0")
      val cache =
        dummyRepoCache.copy(dependencyInfos = versions.zipWithIndex.map { case (version, index) =>
          List(
            DependencyInfo(awaitility % version, List(s"sample-$index/build.sbt"))
          ).withMavenCentral
        })
      val repoConfig = RepoConfig(updates =
        Some(
          UpdatesConfig(
            allowOvertakingUpdates = Some(List(UpdatePattern("org.awaitility".g, None, None)))
          )
        )
      )
      RepoData(repo, cache, repoConfig)
    }
    val update430 = (awaitility % "4.3.0" %> "4.5.0").single
    val update440 = (awaitility % "4.4.0" %> "4.5.0").single
    // The 4.4.0 -> 4.5.0 update only overtakes once sample-0 uses 4.5.0.
    val before = data("4.3.0")
    val after = data("4.5.0")
    val candidateBranches = List("", "-from-4.3.0", "-from-4.4.0")
      .map(suffix => Branch(s"update/awaitility-4.5.0$suffix"))
    val alg = catchUpNurtureAlg
    val initial = MockState.empty.copy(
      execCommands = true,
      commandOutputs = candidateBranches
        .map(branch => gitPush(repoDir, branch) -> Right(List.empty[String]))
        .toMap,
      forgeState = MockForgeState(Map(repo -> RepoState()))
    )
    def prBranches(state: MockState): Set[String] =
      state.forgeState.repos(repo).prs.values.map(_.initialData.head).toSet

    for {
      state0 <- initial.initGitRepo(repoDir, files*)
      updates0 = alg.groupUpdates(before, Nel.of(update430, update440))
      state1 <- alg.updateDependencies(before, repo, master, updates0).runS(state0)
      updates1 = alg.groupUpdates(after, Nel.of(update440))
      state2 <- alg.updateDependencies(after, repo, master, updates1).runS(state1)
    } yield {
      assertEquals(prBranches(state2), prBranches(state1))
      assertEquals(
        prBranches(state2),
        Set(
          s"${repo.owner}:update/awaitility-4.5.0-from-4.3.0",
          s"${repo.owner}:update/awaitility-4.5.0-from-4.4.0"
        )
      )
    }
  }

  for {
    (description, sample1Version, expectedOpen) <- List(
      ("keeps the PR of a version still in use", "4.3.0", 2),
      ("closes the PR of a version no longer in use", "4.3.1", 1)
    )
  } test(s"a catch-up PR $description") {
    val repo = Repo("nurture-alg", s"awaitility-supersede-$sample1Version")
    val repoDir = context.workspaceAlg.repoDir(repo).unsafeRunSync()
    val awaitility = "org.awaitility".g % "awaitility".a
    val files = List("3.1.6", "4.3.0").zipWithIndex.map { case (version, index) =>
      repoDir / s"sample-$index/build.sbt" ->
        s"""libraryDependencies += "org.awaitility" % "awaitility" % "$version" % Test"""
    }
    def data(versions: List[String]): RepoData = {
      val cache =
        dummyRepoCache.copy(dependencyInfos = versions.zipWithIndex.map { case (version, index) =>
          List(
            DependencyInfo(awaitility % version, List(s"sample-$index/build.sbt"))
          ).withMavenCentral
        })
      val allowAwaitility = UpdatePattern("org.awaitility".g, None, None)
      val repoConfig = RepoConfig(updates =
        Some(UpdatesConfig(allowOvertakingUpdates = Some(List(allowAwaitility))))
      )
      RepoData(repo, cache, repoConfig)
    }
    // While 4.3.1 is the latest release, both samples get a PR for it. Once 4.4.0 is out,
    // 3.1.6 selects 4.4.0, but 4.3.0 still prefers its patch release 4.3.1.
    val available = List("4.3.0", "4.3.1", "4.4.0").map(_.v)
    assertEquals("3.1.6".v.selectNext(available), Some("4.4.0".v))
    assertEquals("4.3.0".v.selectNext(available), Some("4.3.1".v))
    val before = data(List("3.1.6", "4.3.0"))
    val after = data(List("3.1.6", sample1Version))
    val firstUpdates = Nel.of(
      (awaitility % "3.1.6" %> "4.3.1").single,
      (awaitility % "4.3.0" %> "4.3.1").single
    )
    val catchUp = (awaitility % "3.1.6" %> "4.4.0").single
    val branches = List("4.3.1-from-3.1.6", "4.3.1-from-4.3.0", "4.4.0-from-3.1.6")
      .map(suffix => Branch(s"update/awaitility-$suffix"))
    val alg = catchUpNurtureAlg
    val initial = MockState.empty.copy(
      execCommands = true,
      commandOutputs =
        branches.map(branch => gitPush(repoDir, branch) -> Right(List.empty[String])).toMap,
      forgeState = MockForgeState(Map(repo -> RepoState()))
    )
    def openPrs(state: MockState): Set[String] =
      state.forgeState
        .repos(repo)
        .prs
        .values
        .collect {
          case pr if !pr.current.state.isClosed => pr.initialData.head
        }
        .toSet

    for {
      state0 <- initial.initGitRepo(repoDir, files*)
      state1 <- alg
        .updateDependencies(before, repo, master, alg.groupUpdates(before, firstUpdates))
        .runS(state0)
      state2 <- alg
        .updateDependencies(after, repo, master, alg.groupUpdates(after, Nel.one(catchUp)))
        .runS(state1)
    } yield {
      assertEquals(openPrs(state1), branches.take(2).map(b => s"${repo.owner}:${b.name}").toSet)
      val expected = branches.drop(3 - expectedOpen).map(b => s"${repo.owner}:${b.name}").toSet
      assertEquals(openPrs(state2), expected)
    }
  }

  test("a group's branch stays the same when one of its artifacts is updated elsewhere") {
    val repo = Repo("nurture-alg", "group-branch-stable")
    val repoDir = context.workspaceAlg.repoDir(repo).unsafeRunSync()
    val core = "org.example".g % "core".a % "1.0.0"
    val http = "org.example".g % "http".a % "1.0.0"
    val files = List(core, http).zipWithIndex.map { case (dependency, index) =>
      repoDir / s"sample-$index/build.sbt" ->
        s"""libraryDependencies += "org.example" % "${dependency.artifactId.name}" % "1.0.0""""
    }
    val allowHttp = UpdatePattern("org.example".g, Some("http"), None)
    val repoConfig =
      RepoConfig(updates = Some(UpdatesConfig(allowOvertakingUpdates = Some(List(allowHttp)))))
    def data(dependencies: List[Dependency], sha1: Sha1): RepoData = {
      val cache = dummyRepoCache.copy(
        sha1 = sha1,
        dependencyInfos = dependencies.zipWithIndex.map { case (dependency, index) =>
          List(DependencyInfo(dependency, List(s"sample-$index/build.sbt"))).withMavenCentral
        }
      )
      RepoData(repo, cache, repoConfig)
    }
    val coreUpdate = (core %> "2.0.0").single
    val httpUpdate = (http %> "2.0.0").single
    // Also accept the branch of the remaining artifact, so that a rename fails the assertion.
    val branches = List("-from-1.0.0", "").map(suffix => Branch(s"update/example-2.0.0$suffix"))
    val alg = catchUpNurtureAlg
    val initial = MockState.empty.copy(
      execCommands = true,
      commandOutputs =
        branches.map(branch => gitPush(repoDir, branch) -> Right(List.empty[String])).toMap,
      forgeState = MockForgeState(Map(repo -> RepoState()))
    )

    for {
      state0 <- initial.initGitRepo(repoDir, files*)
      before = data(List(core, http), dummySha1)
      state1 <- alg
        .updateDependencies(
          before,
          repo,
          master,
          alg.groupUpdates(before, Nel.of(coreUpdate, httpUpdate))
        )
        .runS(state0)
      // Update http on the base branch, so that only core still needs the update.
      state2 <- state1.addFiles(files(1)._1 -> files(1)._2.replace("1.0.0", "2.0.0"))
      state3 <- context.gitAlg.commitAllIfDirty(repo, CommitMsg("Update http"), None).runS(state2)
      sha1 <- context.gitAlg.latestSha1(repo, master).runA(state3)
      after = data(List(core, http.copy(version = "2.0.0".v)), sha1)
      state4 <- alg
        .updateDependencies(after, repo, master, alg.groupUpdates(after, Nel.one(coreUpdate)))
        .runS(state3)
    } yield {
      val expected = Set(s"${repo.owner}:${branches.head.name}")
      assertEquals(openPullRequestBranches(state1, repo), expected)
      assertEquals(openPullRequestBranches(state4, repo), expected)
    }
  }

  test("a catch-up PR closes the PR of a replaced current version with the same target") {
    val repo = Repo("nurture-alg", "replaced-current-version")
    val repoDir = context.workspaceAlg.repoDir(repo).unsafeRunSync()
    val file = repoDir / "build.sbt"
    val content = """libraryDependencies += "org.awaitility" % "awaitility" % "3.1.6""""
    val awaitility = "org.awaitility".g % "awaitility".a
    val allowAwaitility = UpdatePattern("org.awaitility".g, None, None)
    val repoConfig = RepoConfig(updates =
      Some(UpdatesConfig(allowOvertakingUpdates = Some(List(allowAwaitility))))
    )
    def data(version: String, sha1: Sha1): RepoData = {
      val dependencyInfos =
        List(List(DependencyInfo(awaitility % version, List("build.sbt"))).withMavenCentral)
      RepoData(
        repo,
        dummyRepoCache.copy(sha1 = sha1, dependencyInfos = dependencyInfos),
        repoConfig
      )
    }
    val previous = (awaitility % "3.1.6" %> "4.4.0").single
    val replacement = (awaitility % "3.1.7" %> "4.4.0").single
    val branches = List("3.1.6", "3.1.7").map(v => Branch(s"update/awaitility-4.4.0-from-$v"))
    val alg = catchUpNurtureAlg
    val initial = MockState.empty.copy(
      execCommands = true,
      commandOutputs =
        branches.map(branch => gitPush(repoDir, branch) -> Right(List.empty[String])).toMap,
      forgeState = MockForgeState(Map(repo -> RepoState()))
    )

    for {
      state0 <- initial.initGitRepo(repoDir, file -> content)
      before = data("3.1.6", dummySha1)
      state1 <- alg
        .updateDependencies(before, repo, master, alg.groupUpdates(before, Nel.one(previous)))
        .runS(state0)
      // Update 3.1.6 to 3.1.7 on the base branch, so that 3.1.6 is no longer used.
      state2 <- state1.addFiles(file -> content.replace("3.1.6", "3.1.7"))
      state3 <- context.gitAlg
        .commitAllIfDirty(repo, CommitMsg("Update awaitility"), None)
        .runS(state2)
      sha1 <- context.gitAlg.latestSha1(repo, master).runA(state3)
      after = data("3.1.7", sha1)
      state4 <- alg
        .updateDependencies(after, repo, master, alg.groupUpdates(after, Nel.one(replacement)))
        .runS(state3)
    } yield assertEquals(
      openPullRequestBranches(state4, repo),
      Set(s"${repo.owner}:${branches(1).name}")
    )
  }

  test("a catch-up PR keeps the PR of a version that moved to another Scala binary version") {
    val repo = Repo("nurture-alg", "scala-binary-version-change")
    val repoDir = context.workspaceAlg.repoDir(repo).unsafeRunSync()
    val lib213 = "org.example".g % ("lib", "lib_2.13").a
    val lib3 = "org.example".g % ("lib", "lib_3").a
    val files = List("1.0.0", "1.5.0").zipWithIndex.map { case (version, index) =>
      repoDir / s"sample-$index/build.sbt" ->
        s"""scalaVersion := "2.13.18"
           |libraryDependencies += "org.example" %% "lib" % "$version"""".stripMargin
    }
    // One PR per run, so that the PR for 1.5.0 is only created after sample-0 moved to Scala 3.
    val repoConfig = RepoConfig(updates =
      Some(
        UpdatesConfig(
          allowOvertakingUpdates = Some(List(UpdatePattern("org.example".g, Some("lib"), None))),
          limit = Some(NonNegInt.unsafeFrom(1))
        )
      )
    )
    def data(dependencies: List[Dependency], sha1: Sha1): RepoData = {
      val cache = dummyRepoCache.copy(
        sha1 = sha1,
        dependencyInfos = dependencies.zipWithIndex.map { case (dependency, index) =>
          List(DependencyInfo(dependency, List(s"sample-$index/build.sbt"))).withMavenCentral
        }
      )
      RepoData(repo, cache, repoConfig)
    }
    val update100 = (lib213 % "1.0.0" %> "2.0.0").single
    val update150 = (lib213 % "1.5.0" %> "2.0.0").single
    val moved = (lib3 % "1.0.0" %> "2.0.0").single
    val branches = List("1.0.0", "1.5.0").map(v => Branch(s"update/lib-2.0.0-from-$v"))
    val alg = catchUpNurtureAlg
    val initial = MockState.empty.copy(
      execCommands = true,
      commandOutputs =
        branches.map(branch => gitPush(repoDir, branch) -> Right(List.empty[String])).toMap,
      forgeState = MockForgeState(Map(repo -> RepoState()))
    )

    for {
      state0 <- initial.initGitRepo(repoDir, files*)
      before = data(List(lib213 % "1.0.0", lib213 % "1.5.0"), dummySha1)
      state1 <- alg
        .updateDependencies(
          before,
          repo,
          master,
          alg.groupUpdates(before, Nel.of(update100, update150))
        )
        .runS(state0)
      _ = assertEquals(
        openPullRequestBranches(state1, repo),
        Set(s"${repo.owner}:${branches.head.name}")
      )
      // Move sample-0 to Scala 3, so that it uses lib_3 at the same version.
      state2 <- state1.addFiles(files.head._1 -> files.head._2.replace("2.13.18", "3.3.7"))
      state3 <- context.gitAlg.commitAllIfDirty(repo, CommitMsg("Use Scala 3"), None).runS(state2)
      sha1 <- context.gitAlg.latestSha1(repo, master).runA(state3)
      after = data(List(lib3 % "1.0.0", lib213 % "1.5.0"), sha1)
      updates = alg.groupUpdates(after, Nel.of(moved, update150))
      // The PR for 1.5.0 is created first and must not close the PR for 1.0.0.
      _ = assertEquals(
        updates.map(_.asSingleUpdates.map(_.currentVersion)),
        List(List("1.5.0".v), List("1.0.0".v))
      )
      state4 <- alg.updateDependencies(after, repo, master, updates).runS(state3)
      state5 <- alg.updateDependencies(after, repo, master, updates).runS(state4)
    } yield assertEquals(
      openPullRequestBranches(state5, repo),
      branches.map(branch => s"${repo.owner}:${branch.name}").toSet
    )
  }

  test("groupIds excluded by disallowOvertakingUpdates keep their branch names") {
    val repo = Repo("nurture-alg", "disallowed-branch-names")
    val repoDir = context.workspaceAlg.repoDir(repo).unsafeRunSync()
    val lib = "org.example".g % "lib".a % "1.0.0"
    val awaitility = "org.awaitility".g % "awaitility".a % "4.3.0"
    val files = List(lib, awaitility).zipWithIndex.map { case (dependency, index) =>
      repoDir / s"sample-$index/build.sbt" ->
        s"""libraryDependencies += "${dependency.groupId}" % "${dependency.artifactId.name}" % "${dependency.version}""""
    }
    val repoConfig = RepoConfig(updates =
      Some(
        UpdatesConfig(
          allowOvertakingUpdates = Some(List(UpdatePattern("*".g, None, None))),
          disallowOvertakingUpdates = Some(List(UpdatePattern("org.example".g, None, None)))
        )
      )
    )
    val cache = dummyRepoCache.copy(dependencyInfos = List(lib, awaitility).zipWithIndex.map {
      case (dependency, index) =>
        List(DependencyInfo(dependency, List(s"sample-$index/build.sbt"))).withMavenCentral
    })
    val data = RepoData(repo, cache, repoConfig)
    val updates = Nel.of((lib %> "1.0.1").single, (awaitility %> "4.4.0").single)
    val branches = List("update/lib-1.0.1", "update/awaitility-4.4.0-from-4.3.0").map(Branch(_))
    val alg = catchUpNurtureAlg
    val initial = MockState.empty.copy(
      execCommands = true,
      commandOutputs =
        branches.map(branch => gitPush(repoDir, branch) -> Right(List.empty[String])).toMap,
      forgeState = MockForgeState(Map(repo -> RepoState()))
    )

    for {
      state0 <- initial.initGitRepo(repoDir, files*)
      state1 <- alg
        .updateDependencies(data, repo, master, alg.groupUpdates(data, updates))
        .runS(state0)
    } yield assertEquals(
      openPullRequestBranches(state1, repo),
      branches.map(branch => s"${repo.owner}:${branch.name}").toSet
    )
  }

  private def openPullRequestBranches(state: MockState, repo: Repo): Set[String] =
    state.forgeState
      .repos(repo)
      .prs
      .values
      .collect {
        case pr if !pr.current.state.isClosed => pr.initialData.head
      }
      .toSet

  private val master = Branch("master")

  private val circeBuildSbt =
    """val circeVersion = "0.13.0"
      |libraryDependencies ++= Seq(
      |  "io.circe" %% "circe-core" % circeVersion,
      |  "io.circe" %% "circe-parser" % circeVersion
      |)""".stripMargin

  private def circeUpdateData(repo: Repo): UpdateData = {
    val grouped = Update.Grouped(
      "circe",
      Some("Circe updates"),
      List(
        ("io.circe".g % "circe-core".a % "0.13.0" %> "0.14.4").single,
        ("io.circe".g % "circe-parser".a % "0.13.0" %> "0.14.4").single
      )
    )
    val repoData = RepoData(repo, dummyRepoCache, RepoConfig.empty)
    val fork = Repo("scala-steward", repo.repo)
    UpdateData(repoData, fork, grouped, master, dummySha1, Branch("update/circe"))
  }

  private def gitPush(repoDir: File, branch: Branch): Cmd =
    Cmd.git(repoDir, "push", "--force", "--set-upstream", "origin", branch.name)

  private def circeForgeApi(number: Int): HttpApp[MockEff] =
    GitHubAuth.api(List.empty) <+> HttpApp[MockEff] {
      case req @ POST -> Root / "repos" / _ / _ / "pulls" =>
        respondIfBodyListsBothArtifacts(req, number)
      case req @ PATCH -> Root / "repos" / _ / _ / "pulls" / IntVar(_) =>
        respondIfBodyListsBothArtifacts(req, number)
      case POST -> Root / "repos" / _ / _ / "issues" / IntVar(_) / "labels" =>
        Ok(Json.arr())
      case _ => NotFound()
    }

  private def respondIfBodyListsBothArtifacts(
      req: Request[MockEff],
      number: Int
  ): MockEff[Response[MockEff]] =
    req.as[Json].flatMap { json =>
      val body = json.hcursor.get[String]("body").getOrElse("")
      val htmlUrl = s"https://github.com/octocat/Hello-World/pull/$number"
      if (body.contains("circe-core") && body.contains("circe-parser"))
        Ok(json"""{
          "html_url": $htmlUrl,
          "state": "open",
          "number": $number,
          "title": "Circe updates"
        }""")
      else BadRequest(s"PR body does not list both artifacts: $body")
    }

  private def unableToBumpWarnings(state: MockState): Vector[String] =
    state.trace.collect { case Log((_, msg)) if msg.startsWith("Unable to bump version") => msg }

  private val vulnerabilityCheckAlg =
    context(MockConfig.config.copy(enableVulnerabilityCheck = true)).nurtureAlg

  private val akkaHttpCore =
    "com.typesafe.akka".g % ("akka-http-core", "akka-http-core_2.13").a % "10.1.10"

  private val akkaHttpCoreQuery = json"""{
    "queries": [
      {
        "package": { "ecosystem": "Maven", "name": "com.typesafe.akka:akka-http-core_2.13" },
        "version": "10.1.10"
      },
      {
        "package": { "ecosystem": "Maven", "name": "com.typesafe.akka:akka-http-core_2.13" },
        "version": "10.2.10"
      }
    ]
  }"""

  private val akkaHttpCoreKey = ("com.typesafe.akka".g, "akka-http-core")

  private val noVulnerabilities = Map.empty[(GroupId, String), ArtifactVulnerabilities]

  private val fixedVulnerability = Vulnerability(
    id = "GHSA-3hw2-h67c-wq66",
    summary = Some("Uncontrolled Recursion in Akka HTTP"),
    aliases = List("CVE-2021-42697"),
    severity = Some("HIGH")
  )

  private val remainingVulnerability = Vulnerability(
    id = "GHSA-qppj-fm5r-hxr3",
    summary = Some("HTTP/2 Stream Cancellation Attack"),
    aliases = Nil,
    severity = None,
    fixedVersions = Map("com.typesafe.akka:akka-http-core_2.13" -> List("10.2.11".v, "10.5.3".v))
  )

  private val remainingAfterAkkaHttpCoreUpdate =
    RemainingVulnerability(remainingVulnerability, Some("10.2.11".v))

  private val akkaHttpCoreUpdate = (akkaHttpCore %> "10.2.10").single

  private val noExclusions = VulnerabilityCheckConfig()

  private def vulnerabilityUpdateData(update: Update): UpdateData = {
    val repoData =
      RepoData(Repo("scala-steward-org", "scala-steward"), dummyRepoCache, RepoConfig.empty)
    val updateBranch = Branch("update/akka-http-core-10.2.10")
    UpdateData(repoData, repoData.repo, update, Branch("main"), dummySha1, updateBranch)
  }

  private def osvState(
      queryBatchResponse: MockEff[Response[MockEff]],
      expectedQuery: Json = akkaHttpCoreQuery
  ): MockState =
    MockState.empty.copy(clientResponses = HttpApp[MockEff] {
      case request @ POST -> Root / "v1" / "querybatch" =>
        request.as[Json].flatMap { body =>
          if (body == expectedQuery) queryBatchResponse else BadRequest(body)
        }
      case GET -> Root / "v1" / "vulns" / "GHSA-3hw2-h67c-wq66" =>
        Ok(json"""{
          "id": "GHSA-3hw2-h67c-wq66",
          "summary": "Uncontrolled Recursion in Akka HTTP",
          "aliases": ["CVE-2021-42697"],
          "database_specific": { "severity": "HIGH" }
        }""")
      case GET -> Root / "v1" / "vulns" / "GHSA-qppj-fm5r-hxr3" =>
        Ok(json"""{
          "id": "GHSA-qppj-fm5r-hxr3",
          "summary": "HTTP/2 Stream Cancellation Attack",
          "affected": [
            {
              "package": { "name": "com.typesafe.akka:akka-http-core_2.13" },
              "ranges": [
                { "type": "ECOSYSTEM", "events": [{ "introduced": "0" }, { "fixed": "10.2.11" }] },
                { "type": "ECOSYSTEM", "events": [{ "introduced": "10.4.0" }, { "fixed": "10.5.3" }] }
              ]
            }
          ]
        }""")
      case _ => NotFound()
    })

  test("vulnerabilities: advisory fixed by the next version") {
    val state = osvState(Ok(json"""{
      "results": [
        { "vulns": [{ "id": "GHSA-3hw2-h67c-wq66" }, { "id": "GHSA-qppj-fm5r-hxr3" }] },
        { "vulns": [{ "id": "GHSA-qppj-fm5r-hxr3" }] }
      ]
    }"""))
    val obtained = vulnerabilityCheckAlg.vulnerabilities(akkaHttpCoreUpdate, noExclusions)
    val expected = ArtifactVulnerabilities(
      fixed = List(fixedVulnerability),
      remaining = List(remainingAfterAkkaHttpCoreUpdate)
    )
    assertIO(obtained.runA(state), Map(akkaHttpCoreKey -> expected))
  }

  private val pekkoMigrationQuery = json"""{
    "queries": [
      {
        "package": { "ecosystem": "Maven", "name": "com.typesafe.akka:akka-http-core_2.13" },
        "version": "10.1.10"
      },
      {
        "package": { "ecosystem": "Maven", "name": "org.apache.pekko:pekko-http-core_2.13" },
        "version": "1.0.1"
      }
    ]
  }"""

  private val pekkoMigrationUpdate = (akkaHttpCore %> "1.0.1").single
    .migration("org.apache.pekko".g.some, "pekko-http-core".some)

  test("vulnerabilities: artifact migration queries the new artifact") {
    val state = osvState(
      Ok(json"""{ "results": [{ "vulns": [{ "id": "GHSA-3hw2-h67c-wq66" }] }, {}] }"""),
      pekkoMigrationQuery
    )
    val obtained = vulnerabilityCheckAlg.vulnerabilities(pekkoMigrationUpdate, noExclusions)
    val expected = ArtifactVulnerabilities(List(fixedVulnerability), Nil)
    assertIO(obtained.runA(state), Map(akkaHttpCoreKey -> expected))
  }

  test("vulnerabilities: artifact migration to an affected artifact is still affected") {
    val state = osvState(
      Ok(json"""{
        "results": [
          { "vulns": [{ "id": "GHSA-3hw2-h67c-wq66" }] },
          { "vulns": [{ "id": "GHSA-3hw2-h67c-wq66" }] }
        ]
      }"""),
      pekkoMigrationQuery
    )
    val obtained = vulnerabilityCheckAlg.vulnerabilities(pekkoMigrationUpdate, noExclusions)
    val expected =
      ArtifactVulnerabilities(Nil, List(RemainingVulnerability(fixedVulnerability, None)))
    assertIO(obtained.runA(state), Map(akkaHttpCoreKey -> expected))
  }

  test("preparePullRequest with a fixed vulnerability") {
    val state = osvState(Ok(json"""{
      "results": [{ "vulns": [{ "id": "GHSA-3hw2-h67c-wq66" }] }, {}]
    }"""))
    val updateData = vulnerabilityUpdateData(akkaHttpCoreUpdate)
    val edits = List(UpdateEdit(updateData.update.asSingleUpdates.head, Commit(dummySha1)))
    vulnerabilityCheckAlg.preparePullRequest(updateData, edits).runA(state).map { obtained =>
      assert(clue(obtained.labels).contains("security-fix"))
      assert(
        clue(obtained.body).contains(
          """|🔒 Fixes vulnerabilities:
             |  * [GHSA-3hw2-h67c-wq66](https://osv.dev/vulnerability/GHSA-3hw2-h67c-wq66) / CVE-2021-42697 (HIGH): Uncontrolled Recursion in Akka HTTP
             |""".stripMargin
        )
      )
    }
  }

  test("preparePullRequest with a remaining vulnerability") {
    val state = osvState(Ok(json"""{
      "results": [
        { "vulns": [{ "id": "GHSA-qppj-fm5r-hxr3" }] },
        { "vulns": [{ "id": "GHSA-qppj-fm5r-hxr3" }] }
      ]
    }"""))
    val updateData = vulnerabilityUpdateData(akkaHttpCoreUpdate)
    val edits = List(UpdateEdit(updateData.update.asSingleUpdates.head, Commit(dummySha1)))
    vulnerabilityCheckAlg.preparePullRequest(updateData, edits).runA(state).map { obtained =>
      assert(!clue(obtained.labels).contains("security-fix"))
      assert(
        clue(obtained.body).contains(
          """|⚠️ Still affected after this update:
             |  * [GHSA-qppj-fm5r-hxr3](https://osv.dev/vulnerability/GHSA-qppj-fm5r-hxr3): HTTP/2 Stream Cancellation Attack (fixed in `10.2.11`)
             |""".stripMargin
        )
      )
    }
  }

  test("preparePullRequest ignores vulnerabilities of grouped updates without edits") {
    val akkaHttpCoreCurrentQuery = json"""{
      "package": { "ecosystem": "Maven", "name": "com.typesafe.akka:akka-http-core_2.13" },
      "version": "10.1.10"
    }"""
    val state = MockState.empty.copy(clientResponses = HttpApp[MockEff] {
      case request @ POST -> Root / "v1" / "querybatch" =>
        request.as[Json].flatMap { body =>
          val queries = body.hcursor.downField("queries").as[List[Json]].getOrElse(Nil)
          val results = queries.map { query =>
            if (query == akkaHttpCoreCurrentQuery)
              json"""{ "vulns": [{ "id": "GHSA-3hw2-h67c-wq66" }] }"""
            else Json.obj()
          }
          Ok(Json.obj("results" -> Json.fromValues(results)))
        }
      case GET -> Root / "v1" / "vulns" / "GHSA-3hw2-h67c-wq66" =>
        Ok(json"""{ "id": "GHSA-3hw2-h67c-wq66" }""")
      case _ => NotFound()
    })
    val catsEffectUpdate =
      ("org.typelevel".g % ("cats-effect", "cats-effect_2.13").a % "3.3.0" %> "3.4.0").single
    val update =
      Update.Grouped("all", None, List(akkaHttpCoreUpdate, catsEffectUpdate))
    val updateData = vulnerabilityUpdateData(update)
    val edits = List(UpdateEdit(catsEffectUpdate, Commit(dummySha1)))
    vulnerabilityCheckAlg.preparePullRequest(updateData, edits).runA(state).map { obtained =>
      assert(!clue(obtained.labels).contains("security-fix"))
    }
  }

  test("vulnerabilities: none fixed") {
    val state = osvState(Ok(json"""{
      "results": [
        { "vulns": [{ "id": "GHSA-qppj-fm5r-hxr3" }] },
        { "vulns": [{ "id": "GHSA-qppj-fm5r-hxr3" }] }
      ]
    }"""))
    val obtained = vulnerabilityCheckAlg.vulnerabilities(akkaHttpCoreUpdate, noExclusions)
    val expected = ArtifactVulnerabilities(Nil, List(remainingAfterAkkaHttpCoreUpdate))
    assertIO(obtained.runA(state), Map(akkaHttpCoreKey -> expected))
  }

  test("vulnerabilities: none affected") {
    val state = osvState(Ok(json"""{ "results": [{}, {}] }"""))
    val obtained = vulnerabilityCheckAlg.vulnerabilities(akkaHttpCoreUpdate, noExclusions)
    assertIO(obtained.runA(state), noVulnerabilities)
  }

  test("vulnerabilities: excluded artifact is not sent") {
    val exclusions =
      VulnerabilityCheckConfig(Some(List(ArtifactPattern("com.typesafe.*".g, None))))
    val obtained = vulnerabilityCheckAlg.vulnerabilities(akkaHttpCoreUpdate, exclusions)
    obtained.runSA(osvState(InternalServerError())).map { case (state, result) =>
      assertEquals(result, noVulnerabilities)
      assertEquals(state.trace, Vector.empty)
    }
  }

  test("vulnerabilities: disabled by flag") {
    val obtained = context.nurtureAlg.vulnerabilities(akkaHttpCoreUpdate, noExclusions)
    obtained.runSA(osvState(InternalServerError())).map { case (state, result) =>
      assertEquals(result, noVulnerabilities)
      assertEquals(state.trace, Vector.empty)
    }
  }

  test("vulnerabilities: OSV failure is logged and ignored") {
    val obtained = vulnerabilityCheckAlg.vulnerabilities(akkaHttpCoreUpdate, noExclusions)
    obtained.runSA(osvState(InternalServerError())).map { case (state, result) =>
      assertEquals(result, noVulnerabilities)
      assert(state.trace.exists {
        case Log((Some(_), "Vulnerability check failed")) => true
        case _                                            => false
      })
    }
  }
}

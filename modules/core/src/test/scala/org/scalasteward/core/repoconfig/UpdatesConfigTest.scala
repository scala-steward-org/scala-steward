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

package org.scalasteward.core.repoconfig

import cats.kernel.laws.discipline.MonoidTests
import cats.syntax.all.*
import munit.DisciplineSuite
import org.scalasteward.core.TestInstances.*
import org.scalasteward.core.TestSyntax.*
import org.scalasteward.core.coursier.VersionsCache.VersionWithFirstSeen
import org.scalasteward.core.data.*
import org.scalasteward.core.util.{Nel, Timestamp}
import scala.concurrent.duration.DurationInt

class UpdatesConfigTest extends DisciplineSuite {
  checkAll("Monoid[UpdatesConfig]", MonoidTests[UpdatesConfig].monoid)

  private val groupIdA = GroupId("A")
  private val groupIdB = GroupId("B")

  private val a00 = UpdatePattern(groupIdA, None, None)
  private val aa0 = UpdatePattern(groupIdA, Some("a"), None)
  private val ab0 = UpdatePattern(groupIdA, Some("b"), None)
  private val ac0 = UpdatePattern(groupIdA, Some("c"), None)

  private val aa1 = UpdatePattern(groupIdA, Some("a"), Some(VersionPattern(Some("1"))))
  private val aa2 = UpdatePattern(groupIdA, Some("a"), Some(VersionPattern(Some("2"))))
  private val ac3 = UpdatePattern(groupIdA, Some("c"), Some(VersionPattern(Some("3"))))

  private val b00 = UpdatePattern(groupIdB, None, None)

  test("mergePin: basic checks") {
    assertEquals(UpdatesConfig.mergePin(Nil.some, Nil.some), Nil.some)
    assertEquals(UpdatesConfig.mergePin(List(a00).some, Nil.some), List(a00).some)
    assertEquals(UpdatesConfig.mergePin(Nil.some, List(b00).some), List(b00).some)
    assertEquals(UpdatesConfig.mergePin(List(a00).some, List(b00).some), List(a00, b00).some)

    assertEquals(UpdatesConfig.mergePin(List(aa1).some, List(aa1, ac3).some), List(aa1, ac3).some)

    assertEquals(UpdatesConfig.mergePin(List(aa1).some, List(aa2).some), List(aa2).some)
    assertEquals(UpdatesConfig.mergePin(List(aa2).some, List(aa1).some), List(aa1).some)
  }

  test("mergePin: scala 3 LTS") {
    val groupIdScala = GroupId("org.scala-lang")
    val scala = Some("scala3-compiler")
    val s33 = UpdatePattern(groupIdScala, scala, Some(VersionPattern(Some("3.3."))))
    val s34 = UpdatePattern(groupIdScala, scala, Some(VersionPattern(Some("3.4."))))
    val s35 = UpdatePattern(groupIdScala, scala, Some(VersionPattern(Some("3.5."))))

    def mergeDefaultWithLocal(
        default: List[UpdatePattern],
        local: List[UpdatePattern]
    ): List[UpdatePattern] =
      UpdatesConfig.mergePin(default.some, local.some).getOrElse(Nil)

    assertEquals(mergeDefaultWithLocal(default = List(s33), local = Nil), List(s33))
    assertEquals(mergeDefaultWithLocal(default = List(s33), local = List(s34)), List(s34))
    assertEquals(mergeDefaultWithLocal(default = List(s33, s35), local = Nil), List(s33, s35))
    assertEquals(mergeDefaultWithLocal(default = List(s33, s35), local = List(s34)), List(s34))
    assertEquals(
      mergeDefaultWithLocal(default = List(s33, s35), local = List(s34, s35)),
      List(s34, s35)
    )
  }

  test("combine: allowScalaNext prefers the repo config") {
    def combine(global: Option[Boolean], repo: Option[Boolean]): Boolean = {
      val merged = UpdatesConfig(allowScalaNext = global) |+| UpdatesConfig(allowScalaNext = repo)
      merged.allowScalaNextOrDefault
    }

    assertEquals(combine(None, None), false)
    assertEquals(combine(Some(true), None), true)
    assertEquals(combine(None, Some(true)), true)
    assertEquals(combine(Some(true), Some(false)), false)
    assertEquals(combine(Some(false), Some(true)), true)
  }

  test("combine: alwaysLatest is the union of both configs") {
    val global = List(UpdatePattern(GroupId("org.example"), None, None))
    val repo = List(UpdatePattern(GroupId("com.example"), Some("foo"), None))
    val merged =
      UpdatesConfig(alwaysLatest = global.some) |+| UpdatesConfig(alwaysLatest = repo.some)
    assertEquals(merged.alwaysLatestOrDefault, global ++ repo)
  }

  test("combine: allowOvertakingUpdates prefers the repo config") {
    def combine(
        global: Option[List[UpdatePattern]],
        repo: Option[List[UpdatePattern]]
    ): List[UpdatePattern] = {
      val merged = UpdatesConfig(allowOvertakingUpdates = global) |+|
        UpdatesConfig(allowOvertakingUpdates = repo)
      merged.allowOvertakingUpdatesOrDefault
    }

    assertEquals(combine(None, None), Nil)
    assertEquals(combine(Some(List(a00)), None), List(a00))
    assertEquals(combine(None, Some(List(b00))), List(b00))
    assertEquals(combine(Some(List(a00)), Some(Nil)), Nil)
    assertEquals(combine(Some(List(a00)), Some(List(b00))), List(b00))
  }

  test("allowOvertakingUpdates matches dependency patterns and target versions") {
    val update = ("org.awaitility".g % "awaitility".a % "3.1.6" %> "4.4.0").single
    val patterns = List(
      UpdatePattern("org.awaitility".g, None, None),
      UpdatePattern("org.*".g, Some("awaitility"), None),
      UpdatePattern("*".g, None, None),
      UpdatePattern("org.awaitility".g, Some("awaitility"), Some(VersionPattern(Some("4."))))
    )
    patterns.foreach { pattern =>
      assert(
        UpdatesConfig(allowOvertakingUpdates = Some(List(pattern)))
          .isOvertakingUpdateAllowed(update)
      )
    }
    val nonMatching = List(
      UpdatePattern("org.example".g, None, None),
      UpdatePattern("org.awaitility".g, Some("other"), None),
      UpdatePattern("org.awaitility".g, None, Some(VersionPattern(Some("3."))))
    )
    nonMatching.foreach { pattern =>
      assert(
        !UpdatesConfig(allowOvertakingUpdates = Some(List(pattern)))
          .isOvertakingUpdateAllowed(update)
      )
    }
    assert(!UpdatesConfig().isOvertakingUpdateAllowed(update))
  }

  test("tracksPullRequestsPerCurrentVersion only depends on the groupId") {
    def config(patterns: UpdatePattern*) =
      UpdatesConfig(allowOvertakingUpdates = Some(patterns.toList))
    val http = UpdatePattern("org.example".g, Some("http"), Some(VersionPattern(Some("2."))))
    assert(config(http).tracksPullRequestsPerCurrentVersion("org.example".g))
    assert(
      config(UpdatePattern("org.*".g, None, None))
        .tracksPullRequestsPerCurrentVersion("org.example".g)
    )
    assert(!config(http).tracksPullRequestsPerCurrentVersion("org.other".g))
    assert(!UpdatesConfig().tracksPullRequestsPerCurrentVersion("org.example".g))
  }

  test("combine: disallowOvertakingUpdates prefers the repo config") {
    def combine(
        global: Option[List[UpdatePattern]],
        repo: Option[List[UpdatePattern]]
    ): List[UpdatePattern] = {
      val merged = UpdatesConfig(disallowOvertakingUpdates = global) |+|
        UpdatesConfig(disallowOvertakingUpdates = repo)
      merged.disallowOvertakingUpdatesOrDefault
    }

    assertEquals(combine(None, None), Nil)
    assertEquals(combine(Some(List(a00)), None), List(a00))
    assertEquals(combine(None, Some(List(b00))), List(b00))
    assertEquals(combine(Some(List(a00)), Some(Nil)), Nil)
    assertEquals(combine(Some(List(a00)), Some(List(b00))), List(b00))
  }

  test("disallowOvertakingUpdates excludes updates from allowOvertakingUpdates") {
    val scala = ("org.scala-lang".g % "scala-library".a % "2.12.21" %> "2.13.18").single
    val awaitility = ("org.awaitility".g % "awaitility".a % "3.1.6" %> "4.4.0").single
    def config(disallow: UpdatePattern*) = UpdatesConfig(
      allowOvertakingUpdates = Some(List(UpdatePattern("*".g, None, None))),
      disallowOvertakingUpdates = Some(disallow.toList)
    )
    val excluding = List(
      UpdatePattern("org.scala-lang".g, None, None),
      UpdatePattern("org.scala-*".g, None, None),
      UpdatePattern("org.scala-lang".g, Some("scala-library"), None),
      UpdatePattern("org.scala-lang".g, None, Some(VersionPattern(Some("2.13."))))
    )
    excluding.foreach { pattern =>
      assert(config(pattern).isOvertakingUpdateDisallowed(scala), pattern)
      assert(!config(pattern).isOvertakingUpdateAllowed(scala), pattern)
      assert(config(pattern).isOvertakingUpdateAllowed(awaitility), pattern)
    }
    val notExcluding = List(
      UpdatePattern("org.scala-lang".g, Some("scala3-library"), None),
      UpdatePattern("org.scala-lang".g, None, Some(VersionPattern(Some("3."))))
    )
    notExcluding.foreach { pattern =>
      assert(config(pattern).isOvertakingUpdateAllowed(scala), pattern)
    }
    assert(config().isOvertakingUpdateAllowed(scala))
    val onlyDisallow = UpdatesConfig(
      disallowOvertakingUpdates = Some(List(UpdatePattern("org.example".g, None, None)))
    )
    assert(!onlyDisallow.isOvertakingUpdateAllowed(awaitility))
  }

  test("tracksPullRequestsPerCurrentVersion ignores groupIds excluded as a whole") {
    def config(disallow: UpdatePattern*) = UpdatesConfig(
      allowOvertakingUpdates = Some(List(UpdatePattern("*".g, None, None))),
      disallowOvertakingUpdates = Some(disallow.toList)
    )
    val scala = "org.scala-lang".g
    assert(!config(UpdatePattern(scala, None, None)).tracksPullRequestsPerCurrentVersion(scala))
    assert(
      !config(UpdatePattern("org.scala-*".g, None, None)).tracksPullRequestsPerCurrentVersion(scala)
    )
    assert(
      config(UpdatePattern(scala, None, None))
        .tracksPullRequestsPerCurrentVersion("org.awaitility".g)
    )
    // Other artifacts or versions of the groupId may still overtake, so it stays tracked.
    assert(
      config(UpdatePattern(scala, Some("scala-library"), None))
        .tracksPullRequestsPerCurrentVersion(scala)
    )
    assert(
      config(UpdatePattern(scala, None, Some(VersionPattern(Some("2.13.")))))
        .tracksPullRequestsPerCurrentVersion(scala)
    )
  }

  test("mergeAllow: basic checks") {
    assertEquals(UpdatesConfig.mergeAllow(Nil.some, Nil.some), Nil.some)
    assertEquals(UpdatesConfig.mergeAllow(List(a00).some, Nil.some), List(a00).some)
    assertEquals(UpdatesConfig.mergeAllow(Nil.some, List(a00).some), List(a00).some)

    assertEquals(UpdatesConfig.mergeAllow(List(a00).some, List(a00).some), List(a00).some)
    assertEquals(
      UpdatesConfig.mergeAllow(List(a00).some, List(b00).some),
      UpdatesConfig.nonExistingUpdatePattern.some
    )

    assertEquals(
      UpdatesConfig.mergeAllow(List(a00).some, List(aa1, ab0, ac3).some),
      List(aa1, ab0, ac3).some
    )
    assertEquals(
      UpdatesConfig.mergeAllow(List(aa1, ab0, ac3).some, List(a00).some),
      List(aa1, ab0, ac3).some
    )

    assertEquals(UpdatesConfig.mergeAllow(List(aa0).some, List(aa1, aa2).some), List(aa1, aa2).some)
    assertEquals(UpdatesConfig.mergeAllow(List(aa1, aa2).some, List(aa0).some), List(aa1, aa2).some)

    assertEquals(UpdatesConfig.mergeAllow(List(aa0).some, List(aa0, ab0).some), List(aa0).some)
    assertEquals(
      UpdatesConfig.mergeAllow(List(aa0, ab0).some, List(aa0, ab0).some),
      List(aa0, ab0).some
    )

    assertEquals(UpdatesConfig.mergeAllow(List(aa1).some, List(aa1).some), List(aa1).some)
    assertEquals(
      UpdatesConfig.mergeAllow(List(aa1).some, List(aa2).some),
      UpdatesConfig.nonExistingUpdatePattern.some
    )
    assertEquals(
      UpdatesConfig.mergeAllow(List(aa1, ab0, ac0).some, List(aa2, ac0).some),
      List(ac0).some
    )
    assertEquals(
      UpdatesConfig.mergeAllow(List(aa1, aa2).some, List(aa1, aa2).some),
      List(aa1, aa2).some
    )
    assertEquals(UpdatesConfig.mergeAllow(List(aa1, aa2).some, List(aa1, ac3).some), List(aa1).some)
  }

  test("mergeIgnore: basic checks") {
    assertEquals(UpdatesConfig.mergeIgnore(Some(Nil), Some(Nil)), Some(Nil))
    assertEquals(UpdatesConfig.mergeIgnore(Some(List(a00)), Some(Nil)), Some(List(a00)))
    assertEquals(UpdatesConfig.mergeIgnore(Some(Nil), Some(List(b00))), Some(List(b00)))
    assertEquals(
      UpdatesConfig.mergeIgnore(Some(List(aa1, b00)), Some(List(aa1, aa2))),
      Some(List(aa1, b00, aa2))
    )
  }

  test("mergeFileExtensions: basic checks") {
    assertEquals(UpdatesConfig.mergeFileExtensions(None, None), None)
    assertEquals(UpdatesConfig.mergeFileExtensions(None, Some(List("txt"))), Some(List("txt")))
    assertEquals(UpdatesConfig.mergeFileExtensions(Some(List("txt")), None), Some(List("txt")))
    assertEquals(
      UpdatesConfig.mergeFileExtensions(Some(List("txt")), Some(List("txt"))),
      Some(List("txt"))
    )
    assertEquals(
      UpdatesConfig.mergeFileExtensions(Some(List("a", "b", "c")), Some(List("b", "d"))),
      Some(List("b"))
    )
    assertEquals(UpdatesConfig.mergeFileExtensions(Some(List("a")), Some(List("b"))), Some(List()))
  }

  test("fileExtensionsOrDefault: non-set != empty") {
    assertNotEquals(
      UpdatesConfig(fileExtensions = None).fileExtensionsOrDefault,
      UpdatesConfig(fileExtensions = Some(Nil)).fileExtensionsOrDefault
    )
  }

  test("versionsInCooldown leaves out versions that pass cooldown through an older release") {
    val patchCooldown = GroupRepoConfig(
      cooldown = CooldownConfig(1.millis).some,
      dependency =
        UpdatePattern("com.example".g, None, VersionPattern(change = SemVer.Change.Patch.some).some)
    )
    val update = ArtifactUpdateCandidates(
      ArtifactForUpdate(CrossDependency("com.example".g % "widgets".a % "1.0.0")),
      Nel.of(
        VersionWithFirstSeen("1.1.0".v, Some(Timestamp(3))),
        VersionWithFirstSeen("1.1.1".v, Some(Timestamp(8))),
        VersionWithFirstSeen("1.1.2".v, Some(Timestamp(9))),
        VersionWithFirstSeen("1.2.0".v, Some(Timestamp(9)))
      )
    )
    assertEquals(
      UpdatesConfig(cooldown = CooldownConfig(5.millis).some)
        .versionsInCooldown(update, Timestamp(10), List(patchCooldown)),
      List("1.1.2".v, "1.2.0".v)
    )
  }

  test("versionsInCooldown includes versions held back by a skippable step cooldown") {
    val patchCooldown = GroupRepoConfig(
      cooldown = CooldownConfig(1.millis).some,
      dependency =
        UpdatePattern("com.example".g, None, VersionPattern(change = SemVer.Change.Patch.some).some)
    )
    val update = ArtifactUpdateCandidates(
      ArtifactForUpdate(CrossDependency("com.example".g % "widgets".a % "1.0.0")),
      Nel.of(
        VersionWithFirstSeen("1.1.0".v, Some(Timestamp(3))),
        VersionWithFirstSeen("1.1.1".v, Some(Timestamp(10)))
      )
    )
    assertEquals(
      UpdatesConfig(cooldown =
        CooldownConfig(5.millis, skipForVulnerabilityCheck = false.some).some
      )
        .versionsInCooldown(update, Timestamp(10), List(patchCooldown)),
      List("1.1.1".v)
    )
  }
}

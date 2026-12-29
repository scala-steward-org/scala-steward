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

import cats.implicits.*
import cats.{Eq, Monoid}
import eu.timepit.refined.types.numeric.NonNegInt
import io.circe.generic.semiauto.deriveCodec
import io.circe.refined.*
import io.circe.{Codec, Decoder}
import org.scalasteward.core.buildtool.{gradle, maven, mill, sbt}
import org.scalasteward.core.coursier.VersionsCache.VersionWithFirstSeen
import org.scalasteward.core.data.{
  ArtifactForUpdate,
  ArtifactUpdateCandidates,
  GroupId,
  SemVer,
  Update,
  Version
}
import org.scalasteward.core.scalafmt
import org.scalasteward.core.update.FilterAlg.*
import org.scalasteward.core.util.{combineOptions, intellijThisImportIsUsed, Timestamp}

final case class UpdatesConfig(
    private val pin: Option[List[UpdatePattern]] = None,
    private val allow: Option[List[UpdatePattern]] = None,
    private val allowPreReleases: Option[List[UpdatePattern]] = None,
    private val alwaysLatest: Option[List[UpdatePattern]] = None,
    private val ignore: Option[List[UpdatePattern]] = None,
    private val retracted: Option[List[RetractedArtifact]] = None,
    limit: Option[NonNegInt] = UpdatesConfig.defaultLimit,
    private val fileExtensions: Option[List[String]] = None,
    private val cooldown: Option[CooldownConfig] = None,
    private val allowScalaNext: Option[Boolean] = None,
    private val allowOvertakingUpdates: Option[List[UpdatePattern]] = None,
    private val disallowOvertakingUpdates: Option[List[UpdatePattern]] = None
) {
  private[repoconfig] def pinOrDefault: List[UpdatePattern] =
    pin.getOrElse(Nil)

  private def allowOrDefault: List[UpdatePattern] =
    allow.getOrElse(Nil)

  def allowPreReleasesOrDefault: List[UpdatePattern] =
    allowPreReleases.getOrElse(Nil)

  private[repoconfig] def alwaysLatestOrDefault: List[UpdatePattern] =
    alwaysLatest.getOrElse(Nil)

  private def ignoreOrDefault: List[UpdatePattern] =
    ignore.getOrElse(Nil)

  def retractedOrDefault: List[RetractedArtifact] =
    retracted.getOrElse(Nil)

  def allowScalaNextOrDefault: Boolean =
    allowScalaNext.getOrElse(false)

  def allowOvertakingUpdatesOrDefault: List[UpdatePattern] =
    allowOvertakingUpdates.getOrElse(Nil)

  def disallowOvertakingUpdatesOrDefault: List[UpdatePattern] =
    disallowOvertakingUpdates.getOrElse(Nil)

  def isOvertakingUpdateAllowed(update: Update.ForArtifactId): Boolean =
    matchesTargetVersion(allowOvertakingUpdatesOrDefault, update) &&
      !isOvertakingUpdateDisallowed(update)

  def isOvertakingUpdateDisallowed(update: Update.ForArtifactId): Boolean =
    matchesTargetVersion(disallowOvertakingUpdatesOrDefault, update)

  private def matchesTargetVersion(
      patterns: List[UpdatePattern],
      update: Update.ForArtifactId
  ): Boolean =
    UpdatePattern
      .findMatch(patterns, update, include = true)
      .filteredVersions
      .contains(update.nextVersion)

  /** Whether PRs for this groupId are tracked per current version. Only depends on the groupId, so
    * it does not change when some artifacts of a group change. A groupId is not tracked if a
    * pattern in disallowOvertakingUpdates excludes it entirely.
    */
  def tracksPullRequestsPerCurrentVersion(groupId: GroupId): Boolean =
    allowOvertakingUpdatesOrDefault.exists(_.matchesGroupId(groupId)) &&
      !disallowOvertakingUpdatesOrDefault.exists { pattern =>
        pattern.artifactId.isEmpty && pattern.version.isEmpty && pattern.matchesGroupId(groupId)
      }

  def fileExtensionsOrDefault: Set[String] =
    fileExtensions.fold(UpdatesConfig.defaultFileExtensions)(_.toSet)

  def keep(
      update: ArtifactUpdateCandidates,
      currentTime: Timestamp,
      dependencyOverrides: List[GroupRepoConfig],
      cooldownExempt: Option[Version]
  ): FilterResult =
    isAllowed(update)
      .flatMap(isPinned)
      .flatMap(isIgnored)
      .flatMap(isTooRecent(_, update, currentTime, dependencyOverrides, cooldownExempt))

  def versionsInCooldown(
      update: ArtifactUpdateCandidates,
      currentTime: Timestamp,
      dependencyOverrides: List[GroupRepoConfig]
  ): List[Version] =
    isAllowed(update)
      .flatMap(isPinned)
      .flatMap(isIgnored)
      .toList
      .flatMap { allowed =>
        val passed =
          versionsPassingCooldown(update, currentTime, dependencyOverrides, skipAllowed = false)
        val passedForVulnerabilityFix =
          versionsPassingCooldown(update, currentTime, dependencyOverrides, skipAllowed = true)
        allowed.newerVersions.toList
          .filter(passedForVulnerabilityFix.contains)
          .filterNot(passed.contains)
      }

  def preRelease(update: ArtifactUpdateCandidates): FilterResult =
    isAllowedPreReleases(update)

  def isAlwaysLatest(update: ArtifactUpdateCandidates): Boolean =
    UpdatePattern.findMatch(alwaysLatestOrDefault, update, include = true).filteredVersions.nonEmpty

  private def isAllowedPreReleases(update: ArtifactUpdateCandidates): FilterResult = {
    val m = UpdatePattern.findMatch(allowPreReleasesOrDefault, update, include = true)
    if (m.filteredVersions.nonEmpty)
      Right(update)
    else Left(NotAllowedByConfig(update))
  }

  private def isAllowed(update: ArtifactUpdateCandidates): FilterResult =
    if (allowOrDefault.isEmpty) Right(update)
    else {
      val m = UpdatePattern.findMatch(allowOrDefault, update, include = true)
      update.filterVersions(m.filteredVersions.contains).toRight(NotAllowedByConfig(update))
    }

  private def isPinned(update: ArtifactUpdateCandidates): FilterResult = {
    val m = UpdatePattern.findMatch(pinOrDefault, update, include = true)
    if (m.byArtifactId.isEmpty) Right(update)
    else update.filterVersions(m.filteredVersions.contains).toRight(VersionPinnedByConfig(update))
  }

  private def isIgnored(update: ArtifactUpdateCandidates): FilterResult = {
    val m = UpdatePattern.findMatch(ignoreOrDefault, update, include = false)
    update.filterVersions(m.filteredVersions.contains).toRight(IgnoredByConfig(update))
  }

  private def isTooRecent(
      allowed: ArtifactUpdateCandidates,
      update: ArtifactUpdateCandidates,
      currentTime: Timestamp,
      dependencyOverrides: List[GroupRepoConfig],
      cooldownExempt: Option[Version]
  ): FilterResult = {
    val passed =
      versionsPassingCooldown(update, currentTime, dependencyOverrides, skipAllowed = false)
    allowed
      .filterVersions(version => cooldownExempt.contains(version) || passed.contains(version))
      .toRight(TooRecentForCooldown(allowed))
  }

  private def versionsPassingCooldown(
      update: ArtifactUpdateCandidates,
      currentTime: Timestamp,
      dependencyOverrides: List[GroupRepoConfig],
      skipAllowed: Boolean
  ): Set[Version] = {
    val current = update.artifactForUpdate.currentVersion
    def isOldEnough(from: Version, to: VersionWithFirstSeen): Boolean =
      cooldownFor(update.artifactForUpdate, Version.Update(from, to.version), dependencyOverrides)
        .forall { config =>
          (skipAllowed && config.skipForVulnerabilityCheckOrDefault) ||
          to.isOlderThan(config.minimumAge, currentTime)
        }
    def isSemVerRelease(version: Version): Boolean =
      SemVer.parse(version.value).exists(v => v.preRelease.isEmpty && v.buildMetadata.isEmpty)
    update.newerVersionsWithFirstSeen.toList
      .sortBy(_.version)
      .foldLeft((Set.empty[Version], current)) { case ((passed, steppingStone), to) =>
        if (isOldEnough(current, to) || isOldEnough(steppingStone, to))
          (passed + to.version, if (isSemVerRelease(to.version)) to.version else steppingStone)
        else (passed, steppingStone)
      }
      ._1
  }

  private def cooldownFor(
      artifactForUpdate: ArtifactForUpdate,
      versionUpdate: Version.Update,
      dependencyOverrides: List[GroupRepoConfig]
  ): Option[CooldownConfig] =
    dependencyOverrides
      .collectFirstSome { groupRepoConfig =>
        Option
          .when(groupRepoConfig.dependency.matches(artifactForUpdate, versionUpdate))(
            groupRepoConfig.cooldown
          )
          .flatten
      }
      .orElse(cooldown)
}

object UpdatesConfig {
  val defaultFileExtensions: Set[String] =
    Set(
      ".mill",
      ".sbt",
      ".sbt.shared",
      ".sc",
      ".scala",
      ".sdkmanrc",
      ".yml",
      "mise.toml",
      "mise/config.toml",
      gradle.libsVersionsTomlName,
      maven.pomXmlName,
      mill.MillAlg.millVersionName,
      sbt.buildPropertiesName,
      scalafmt.scalafmtConfName
    )

  val defaultLimit: Option[NonNegInt] = None

  implicit val updatesConfigEq: Eq[UpdatesConfig] =
    Eq.fromUniversalEquals

  implicit val updatesConfigCodec: Codec[UpdatesConfig] =
    deriveCodec

  implicit val updatesConfigMonoid: Monoid[UpdatesConfig] =
    Monoid.instance(
      UpdatesConfig(),
      (x, y) =>
        UpdatesConfig(
          pin = mergePin(x.pin, y.pin),
          allow = mergeAllow(x.allow, y.allow),
          allowPreReleases = mergeAllow(x.allowPreReleases, y.allowPreReleases),
          alwaysLatest = mergeIgnore(x.alwaysLatest, y.alwaysLatest),
          ignore = mergeIgnore(x.ignore, y.ignore),
          retracted = x.retracted |+| y.retracted,
          limit = x.limit.orElse(y.limit),
          fileExtensions = mergeFileExtensions(x.fileExtensions, y.fileExtensions),
          cooldown = mergeCooldown(x.cooldown, y.cooldown),
          allowScalaNext = y.allowScalaNext.orElse(x.allowScalaNext),
          allowOvertakingUpdates = y.allowOvertakingUpdates.orElse(x.allowOvertakingUpdates),
          disallowOvertakingUpdates =
            y.disallowOvertakingUpdates.orElse(x.disallowOvertakingUpdates)
        )
    )

  //  Strategy: union with repo preference in terms of revision
  private[repoconfig] def mergePin(
      x: Option[List[UpdatePattern]],
      y: Option[List[UpdatePattern]]
  ): Option[List[UpdatePattern]] = combineOptions(x, y) { (x, y) =>
    x.filterNot { p1 =>
      y.exists(p2 => p1.groupId === p2.groupId && p1.artifactId === p2.artifactId)
    } ::: y
  }

  private[repoconfig] val nonExistingUpdatePattern: List[UpdatePattern] =
    List(UpdatePattern(GroupId("non-exist"), None, None))

  //  Strategy: superset
  //  Xa.Ya.Za |+| Xb.Yb.Zb
  private[repoconfig] def mergeAllow(
      x: Option[List[UpdatePattern]],
      y: Option[List[UpdatePattern]]
  ): Option[List[UpdatePattern]] = combineOptions(x, y) { (x, y) =>
    (x, y) match {
      case (Nil, second) => second
      case (first, Nil)  => first
      case _             =>
        //  remove duplicates first by calling .distinct
        val xm: Map[GroupId, List[UpdatePattern]] = x.distinct.groupBy(_.groupId)
        val ym: Map[GroupId, List[UpdatePattern]] = y.distinct.groupBy(_.groupId)
        val builder = new collection.mutable.ListBuffer[UpdatePattern]()

        //  first of all, we only allow intersection (superset)
        val keys = xm.keySet.intersect(ym.keySet)

        keys.foreach { groupId =>
          builder ++= mergeAllowGroupId(xm(groupId), ym(groupId))
        }

        if (builder.isEmpty) nonExistingUpdatePattern
        else builder.distinct.toList
    }
  }

  //  merge UpdatePattern for same group id
  private def mergeAllowGroupId(
      x: List[UpdatePattern],
      y: List[UpdatePattern]
  ): List[UpdatePattern] =
    (x.exists(_.isWholeGroupIdAllowed), y.exists(_.isWholeGroupIdAllowed)) match {
      case (true, _) => y
      case (_, true) => x
      case _         =>
        //  case with concrete artifacts / versions
        val builder = new collection.mutable.ListBuffer[UpdatePattern]()
        val xByArtifacts = x.groupBy(_.artifactId)
        val yByArtifacts = y.groupBy(_.artifactId)

        x.foreach { updatePattern =>
          if (satisfyUpdatePattern(updatePattern, yByArtifacts))
            builder += updatePattern
        }
        y.foreach { updatePattern =>
          if (satisfyUpdatePattern(updatePattern, xByArtifacts))
            builder += updatePattern
        }

        if (builder.isEmpty) nonExistingUpdatePattern
        else builder.toList
    }

  private def satisfyUpdatePattern(
      targetUpdatePattern: UpdatePattern,
      comparedUpdatePatternsByArtifact: Map[Option[String], List[UpdatePattern]]
  ): Boolean =
    comparedUpdatePatternsByArtifact.get(targetUpdatePattern.artifactId).exists { matchedVersions =>
      //  For simplicity I'm using direct equals here between versions. Feel free to make it more advanced
      matchedVersions.exists(up => up.version.isEmpty || up.version === targetUpdatePattern.version)
    }

  //  Strategy: union
  private[repoconfig] def mergeIgnore(
      x: Option[List[UpdatePattern]],
      y: Option[List[UpdatePattern]]
  ): Option[List[UpdatePattern]] = combineOptions(x, y) { (x, y) =>
    x ::: y.filterNot(x.contains)
  }

  private[repoconfig] def mergeFileExtensions(
      x: Option[List[String]],
      y: Option[List[String]]
  ): Option[List[String]] =
    combineOptions(x, y)(_.intersect(_))

  private[repoconfig] def mergeCooldown(
      x: Option[CooldownConfig],
      y: Option[CooldownConfig]
  ): Option[CooldownConfig] = (y ++ x).headOption // for now, simply let local override global

  intellijThisImportIsUsed(refinedDecoder: Decoder[NonNegInt])
}

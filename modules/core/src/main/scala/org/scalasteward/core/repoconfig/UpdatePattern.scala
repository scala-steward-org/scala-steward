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

import cats.syntax.all.*
import io.circe.Codec
import io.circe.generic.semiauto.*
import org.scalasteward.core.data.{ArtifactForUpdate, ArtifactUpdateVersions, GroupId, Version}
import org.scalasteward.core.util.string.wildcardRegex

final case class UpdatePattern(
    groupId: GroupId,
    artifactId: Option[String],
    version: Option[VersionPattern]
) {
  def isWholeGroupIdAllowed: Boolean = artifactId.isEmpty && version.isEmpty

  private lazy val groupIdRegex = wildcardRegex(groupId.value)

  /** Returns `true` if `other` equals this pattern's `groupId`, where every `*` in the latter
    * matches one or more arbitrary characters.
    */
  def matchesGroupId(other: GroupId): Boolean =
    groupIdRegex.matches(other.value)

  def matches(artifactForUpdate: ArtifactForUpdate, versionUpdate: Version.Update): Boolean =
    matchesGroupId(artifactForUpdate.groupId) &&
      artifactId.forall(_ === artifactForUpdate.artifactId.name) &&
      version.forall(_.matches(versionUpdate))
}

object UpdatePattern {
  final case class MatchResult(
      byArtifactId: List[UpdatePattern],
      filteredVersions: Set[Version]
  )

  def findMatch(
      patterns: List[UpdatePattern],
      update: ArtifactUpdateVersions,
      include: Boolean
  ): MatchResult = {
    val artifactForUpdate = update.artifactForUpdate
    val byGroupId = patterns.filter(_.matchesGroupId(artifactForUpdate.groupId))
    val byArtifactId =
      byGroupId.filter(_.artifactId.forall(_ === artifactForUpdate.artifactId.name))
    val filteredVersions = update.refersToUpdateVersions.filter { newVersion =>
      val versionUpdate = Version.Update(artifactForUpdate.currentVersion, newVersion)
      byArtifactId.exists(_.version.forall(_.matches(versionUpdate))) === include
    }
    MatchResult(byArtifactId, filteredVersions.toSet)
  }

  implicit val updatePatternCodec: Codec[UpdatePattern] =
    deriveCodec
}

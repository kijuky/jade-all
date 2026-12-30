// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.acl

import java.time.Instant
import java.time.ZoneOffset
import java.time.format.DateTimeFormatter
import scala.util.Try

/** FIPA の日時の形 `yyyymmddThhmmssmmmZ` です。 */
private[jade] object FipaDate {
  private val written =
    DateTimeFormatter
      .ofPattern("yyyyMMdd'T'HHmmssSSS'Z'")
      .withZone(ZoneOffset.UTC)

  // 末尾の Z が無いものは、送り手の時刻帯が分からないので UTC とみなします
  private val readable =
    DateTimeFormatter
      .ofPattern("yyyyMMdd'T'HHmmssSSS['Z']")
      .withZone(ZoneOffset.UTC)

  def write(at: Instant): String =
    written.format(at)

  def read(value: String): Option[Instant] =
    Try(Instant.from(readable.parse(value))).toOption
}

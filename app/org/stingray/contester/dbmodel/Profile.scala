package org.stingray.contester.dbmodel

import slick.basic.Capability
import slick.jdbc.JdbcCapabilities
import com.github.tminglei.slickpg._
import play.api.libs.json.{JsValue, Json}

trait MyPostgresProfile extends ExPostgresProfile
  with PgArraySupport
  with PgDate2Support
  with PgDateSupportJoda
  with PgRangeSupport
  with PgHStoreSupport
  with PgPlayJsonSupport
  with PgSearchSupport
  with PgNetSupport
  with PgLTreeSupport
  with PgEnumSupport {
  def pgjson = "jsonb" // jsonb support is in postgres 9.4.0 onward; for 9.3.x use "json"

  // Add back `capabilities.insertOrUpdate` to enable native `upsert` support; for postgres 9.5+
  override protected def computeCapabilities: Set[Capability] =
    super.computeCapabilities + JdbcCapabilities.insertOrUpdate

  override val api = MyAPI

  object MyAPI extends API with ArrayImplicits
    with DateTimeImplicits
    with JsonImplicits
    with NetImplicits
    with LTreeImplicits
    with RangeImplicits
    with HStoreImplicits
    with SearchImplicits
    with SearchAssistants {
    /** `participants.unrated`, the PG enum `credential_unrated`; NULL (None) is a rated participant. */
    implicit val unratedTypeMapper: slick.jdbc.JdbcType[Unrated] =
      createEnumJdbcType[Unrated]("credential_unrated", Unrated.toDb, Unrated.fromDb, quoteName = false)
    /** `contest_rounds.disqualified_display`, stored as text (`hidden`, `bottom`, `in_place`). */
    implicit val disqualifiedDisplayTypeMapper: slick.jdbc.JdbcType[DisqualifiedDisplay] =
      MappedColumnType.base[DisqualifiedDisplay, String](DisqualifiedDisplay.toDb, DisqualifiedDisplay.fromDb)
    implicit val strListTypeMapper = new SimpleArrayJdbcType[String]("text").to(_.toList)
    implicit val playJsonArrayTypeMapper =
      new AdvancedArrayJdbcType[JsValue](pgjson,
        (s) => utils.SimpleArrayUtils.fromString[JsValue](Json.parse(_))(s).orNull,
        (v) => utils.SimpleArrayUtils.mkString[JsValue](_.toString())(v)
      ).to(_.toList)
  }
}

object MyPostgresProfile extends MyPostgresProfile
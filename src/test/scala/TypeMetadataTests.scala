package org.mojoz.metadata


import org.mojoz.metadata.in.{JdbcTableDefLoader, YamlMd, YamlTableDefLoader, YamlTypeDefLoader}
import org.mojoz.metadata.in.JdbcTableDefLoader.JdbcColumnType
import org.mojoz.metadata.out.DdlGenerator
import org.scalatest.flatspec.{AnyFlatSpec => FlatSpec}
import org.scalatest.matchers.should.Matchers

import java.sql.Types

class TypeMetadataTests extends FlatSpec with Matchers {

  "type metadata" should "return custom types last" in {
    TypeMetadata.customizedTypeDefs.map(_.name).filterNot(_.startsWith("ora_")) shouldBe Seq(
      "string",
      "date",
      "time",
      "timestamptz",
      "timetz",
      "short",
      "int",
      "long",
      "integer",
      "float",
      "double",
      "decimal",
      "boolean",
      "bytes",
      "json",
      "any",
      "dateTime",
    )
  }

  "type metadata" should "load types" in {
    // load from multidoc
    val tm = YamlTypeDefLoader(YamlMd.fromString("""
---
type:       boolean
scala name: MyBoolean
yaml:
- bool
oracle sql:
- numeric(1)
---
type:       float
scala name: java.lang.Double
jdbc:
- FLOAT
""".trim)).typeDefs

    // load from collection
    val tc = YamlTypeDefLoader(YamlMd.fromString("""
-
  type:       boolean
  scala name: MyBoolean
  yaml:
  - bool
  oracle sql:
  - numeric(1)
-
  type:       float
  scala name: java.lang.Double
  jdbc:
  - FLOAT
""".trim)).typeDefs

    // check
    tm.size shouldBe 2
    tc.size shouldBe 2
    tm shouldBe tc
  }


  "type metadata" should "merge types" in {
    val customTypes = YamlTypeDefLoader(YamlMd.fromString("""
type:       boolean
scala name: MyBoolean
yaml:
- bool
oracle sql:
- numeric(1)

type:       float
scala name: java.lang.Double
jdbc:
- FLOAT

type:       double
scala name: java.lang.Double
jdbc:
- DOUBLE
    """.trim)).typeDefs
    val mergedTypes       = TypeMetadata.mergeTypeDefs(customTypes, TypeMetadata.defaultTypeDefs)
    val nameToType        = mergedTypes.map(t => t.name -> t).toMap

    customTypes.find(_.name == "boolean").get.withFallback(
      TypeMetadata.defaultTypeDefs.find(_.name == "boolean").get
    ) shouldBe nameToType("boolean")

    nameToType("boolean").targetNames shouldBe Map(
      "json"  -> "boolean",
      "scala" -> "MyBoolean",
      "xsd"   -> "boolean",
    )
    nameToType("boolean").yamlLoad.size shouldBe 1
    nameToType("boolean").yamlLoad.head.typeName shouldBe Some("bool")

    nameToType("float").yamlLoad.size shouldBe 1
    nameToType("float").yamlLoad.head.typeName shouldBe Some("float")

    val ddlWriteForB  = nameToType("boolean").ddlWrite
    ddlWriteForB("sql").size shouldBe 1
    ddlWriteForB("sql").head.targetNamePattern shouldBe "boolean"
    ddlWriteForB("postgresql").size shouldBe 1
    ddlWriteForB("postgresql").head.targetNamePattern shouldBe "bool"
    ddlWriteForB("oracle sql").size shouldBe 1
    ddlWriteForB("oracle sql").head.targetNamePattern shouldBe "numeric(1)"

    val jdbcInfoForB  = nameToType("boolean").jdbcLoad
    jdbcInfoForB.size shouldBe 2
    jdbcInfoForB("jdbc").size shouldBe 2
    jdbcInfoForB("jdbc").head.jdbcTypeCode shouldBe Types.BIT
    jdbcInfoForB("jdbc").head.jdbcTypeNameOrCode shouldBe "BIT"
    jdbcInfoForB("jdbc").tail.head.jdbcTypeCode shouldBe Types.BOOLEAN
    jdbcInfoForB("jdbc").tail.head.jdbcTypeNameOrCode shouldBe "BOOLEAN"

    val jdbcInfoForF  = nameToType("float").jdbcLoad
    jdbcInfoForF.size shouldBe 1
    jdbcInfoForF("jdbc").size shouldBe 1
    jdbcInfoForF("jdbc").head.jdbcTypeCode shouldBe Types.FLOAT
    jdbcInfoForF("jdbc").head.jdbcTypeNameOrCode shouldBe "FLOAT"

    val jdbcInfoForD  = nameToType("double").jdbcLoad
    jdbcInfoForD.size shouldBe 1
    jdbcInfoForD("jdbc").size shouldBe 1
    jdbcInfoForD("jdbc").head.jdbcTypeCode shouldBe Types.DOUBLE
    jdbcInfoForD("jdbc").head.jdbcTypeNameOrCode shouldBe "DOUBLE"
  }

  "timestamptz and timetz" should "map to java.time types and database types" in {
    val types = TypeMetadata.customizedTypeDefs.map(t => t.name -> t).toMap
    types("timestamptz").targetNames shouldBe Map(
      "json" -> "string",
      "scala" -> "java.time.OffsetDateTime",
      "xsd" -> "dateTime",
    )
    types("timetz").targetNames shouldBe Map(
      "json" -> "string",
      "scala" -> "java.time.OffsetTime",
      "xsd" -> "time",
    )

    val md = YamlMd.fromString("""
table: tz
columns:
- ts    timestamptz
- t     timetz
- tsa * timestamptz
- ta  * timetz
""".trim)
    val tableDef = YamlTableDefLoader(md).tableDefs.head
    tableDef.cols.map(_.type_.name) shouldBe Seq("timestamptz", "timetz", "timestamptz[]", "timetz[]")

    val tables = List(tableDef)
    val pgDdl = DdlGenerator.postgresql().schema(tables)
    pgDdl should include ("ts timestamptz")
    pgDdl should include ("t timetz")
    pgDdl should include ("tsa timestamptz[]")
    pgDdl should include ("ta timetz[]")

    val sqlDdl = DdlGenerator().schema(tables)
    sqlDdl should include ("ts timestamp with time zone")
    sqlDdl should include ("t time with time zone")

    val oraDdl = DdlGenerator.oracle().schema(tables)
    oraDdl should include ("ts timestamp with time zone")
    oraDdl should include ("t time with time zone")

    val cql = DdlGenerator.cassandra().schema(tables)
    cql should include ("ts timestamp")
    cql should include ("t time")

    val pg = new JdbcTableDefLoader.Postgresql()
    def sameAsJdbcCode(name: String, code: Int, size: Int, frac: Int) =
      pg.toMojozType(JdbcColumnType(name, code, size, frac)) shouldBe
        pg.jdbcTypeToMojozType(code, size, frac)
    sameAsJdbcCode("timestamp", Types.TIMESTAMP, 29, 6)
    sameAsJdbcCode("time", Types.TIME, 15, 6)
    sameAsJdbcCode("date", Types.DATE, 13, 0)
    sameAsJdbcCode("int4", Types.INTEGER, 10, 0)
    sameAsJdbcCode("int8", Types.BIGINT, 19, 0)
    sameAsJdbcCode("int2", Types.SMALLINT, 5, 0)
    sameAsJdbcCode("numeric", Types.NUMERIC, 10, 0)
    sameAsJdbcCode("numeric", Types.NUMERIC, 26, 6)
    sameAsJdbcCode("bool", Types.BIT, 1, 0)
    sameAsJdbcCode("text", Types.VARCHAR, 2147483647, 0)
    sameAsJdbcCode("varchar", Types.VARCHAR, 60, 0)
    sameAsJdbcCode("bytea", Types.BINARY, 2147483647, 0)
    sameAsJdbcCode("float4", Types.REAL, 8, 8)
    sameAsJdbcCode("float8", Types.DOUBLE, 17, 17)
    sameAsJdbcCode("jsonb", Types.OTHER, 2147483647, 0)

    pg.toMojozType(JdbcColumnType("timestamptz", Types.TIMESTAMP, 35, 6)).name shouldBe "timestamptz"
    pg.toMojozType(JdbcColumnType("timetz", Types.TIME, 21, 6)).name shouldBe "timetz"
    pg.toMojozType(JdbcColumnType("_timestamptz", Types.ARRAY, 35, 6)).name shouldBe "timestamptz[]"
    pg.toMojozType(JdbcColumnType("_timetz", Types.ARRAY, 21, 6)).name shouldBe "timetz[]"
    pg.toMojozType(JdbcColumnType("_timestamp", Types.ARRAY, 29, 6)).name shouldBe "dateTime[]"

    val h2 = new JdbcTableDefLoader.H2()
    h2.toMojozType(JdbcColumnType("TIMESTAMP", Types.TIMESTAMP, 26, 6)).name shouldBe "dateTime"
    h2.toMojozType(JdbcColumnType("TIME", Types.TIME, 8, 0)).name shouldBe "time"
    h2.toMojozType(JdbcColumnType("TIMESTAMP WITH TIME ZONE", Types.TIMESTAMP_WITH_TIMEZONE, 32, 6)).name shouldBe "timestamptz"
    h2.toMojozType(JdbcColumnType("TIME WITH TIME ZONE", Types.TIME_WITH_TIMEZONE, 14, 0)).name shouldBe "timetz"
    h2.toMojozType(JdbcColumnType("TIMESTAMP WITH TIME ZONE ARRAY", Types.ARRAY, 0, 0)).name shouldBe "timestamptz[]"
    h2.toMojozType(JdbcColumnType("TIME WITH TIME ZONE ARRAY", Types.ARRAY, 0, 0)).name shouldBe "timetz[]"

    val oracle = new JdbcTableDefLoader.Oracle()
    oracle.toMojozType(JdbcColumnType("TIMESTAMP WITH TIME ZONE", -101, 0, 6)).name shouldBe "timestamptz"
    oracle.jdbcTypeToMojozType(Types.TIMESTAMP_WITH_TIMEZONE, 0, 6).name shouldBe "timestamptz"
  }
}

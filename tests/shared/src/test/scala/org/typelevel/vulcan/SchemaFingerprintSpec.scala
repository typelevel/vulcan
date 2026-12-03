/*
 * Copyright 2019 OVO Energy Limited
 *
 * SPDX-License-Identifier: Apache-2.0
 */

package org.typelevel.vulcan

object SchemaFingerprintSpec extends BaseSuite {

  /** Schemas with their canonical form and fingerprint, from the schema tests of the Avro project. */
  private val AvroSchemaTests: List[(String, String, Long)] =
    List(
      ("\"null\"", "\"null\"", 7195948357588979594L),
      ("\"boolean\"", "\"boolean\"", -6970731678124411036L),
      ("\"int\"", "\"int\"", 8247732601305521295L),
      ("\"long\"", "\"long\"", -3434872931120570953L),
      ("\"float\"", "\"float\"", 5583340709985441680L),
      ("\"double\"", "\"double\"", -8181574048448539266L),
      ("\"bytes\"", "\"bytes\"", 5746618253357095269L),
      ("\"string\"", "\"string\"", -8142146995180207161L),
      ("[  ]", "[]", -1241056759729112623L),
      ("""[ "int"  ]""", """["int"]""", -5232228896498058493L),
      ("""[ "int" , {"type":"boolean"} ]""", """["int","boolean"]""", 5392556393470105090L),
      (
        """{"fields":[], "type":"record", "name":"foo"}""",
        """{"name":"foo","type":"record","fields":[]}""",
        -4824392279771201922L
      ),
      (
        """{"fields":[], "type":"record", "name":"foo", "namespace":"x.y"}""",
        """{"name":"x.y.foo","type":"record","fields":[]}""",
        5916914534497305771L
      ),
      (
        """{"fields":[], "type":"record", "name":"a.b.foo", "namespace":"x.y"}""",
        """{"name":"a.b.foo","type":"record","fields":[]}""",
        -4616218487480524110L
      ),
      (
        """{"fields":[], "type":"record", "name":"foo", "doc":"Useful info"}""",
        """{"name":"foo","type":"record","fields":[]}""",
        -4824392279771201922L
      ),
      (
        """{"fields":[], "type":"record", "name":"foo", "aliases":["foo","bar"]}""",
        """{"name":"foo","type":"record","fields":[]}""",
        -4824392279771201922L
      ),
      (
        """{"fields":[], "type":"record", "name":"foo", "doc":"foo", "aliases":["foo","bar"]}""",
        """{"name":"foo","type":"record","fields":[]}""",
        -4824392279771201922L
      ),
      (
        """{"fields":[{"type":{"type":"boolean"}, "name":"f1"}], "type":"record", "name":"foo"}""",
        """{"name":"foo","type":"record","fields":[{"name":"f1","type":"boolean"}]}""",
        7843277075252814651L
      ),
      (
        """{ "fields":[{"type":"boolean", "aliases":[], "name":"f1", "default":true}, {"order":"descending","name":"f2","doc":"Hello","type":"int"}], "type":"record", "name":"foo" }""",
        """{"name":"foo","type":"record","fields":[{"name":"f1","type":"boolean"},{"name":"f2","type":"int"}]}""",
        -4860222112080293046L
      ),
      (
        """{"type":"enum", "name":"foo", "symbols":["A1"]}""",
        """{"name":"foo","type":"enum","symbols":["A1"]}""",
        -6342190197741309591L
      ),
      (
        """{"namespace":"x.y.z", "type":"enum", "name":"foo", "doc":"foo bar", "symbols":["A1", "A2"]}""",
        """{"name":"x.y.z.foo","type":"enum","symbols":["A1","A2"]}""",
        -4448647247586288245L
      ),
      (
        """{"name":"foo","type":"fixed","size":15}""",
        """{"name":"foo","type":"fixed","size":15}""",
        1756455273707447556L
      ),
      (
        """{"namespace":"x.y.z", "type":"fixed", "name":"foo", "doc":"foo bar", "size":32}""",
        """{"name":"x.y.z.foo","type":"fixed","size":32}""",
        -3064184465700546786L
      ),
      (
        """{ "items":{"type":"null"}, "type":"array"}""",
        """{"type":"array","items":"null"}""",
        -589620603366471059L
      ),
      (
        """{ "values":"string", "type":"map"}""",
        """{"type":"map","values":"string"}""",
        -8732877298790414990L
      ),
      (
        """{"name":"PigValue","type":"record", "fields":[{"name":"value", "type":["null", "int", "long", "PigValue"]}]}""",
        """{"name":"PigValue","type":"record","fields":[{"name":"value","type":["null","int","long","PigValue"]}]}""",
        -1759257747318642341L
      )
    )

  pureTest("Schema canonicalForm should be the same as in the Avro schema tests") {
    forEach(AvroSchemaTests) { case (json, canonicalForm, _) =>
      expect.same(Right(canonicalForm), Schema.parse(json).map(_.canonicalForm))
    }
  }

  pureTest("Schema fingerprint64 should be the same as in the Avro schema tests") {
    forEach(AvroSchemaTests) { case (json, _, fingerprint) =>
      expect.same(Right(fingerprint), Schema.parse(json).map(_.fingerprint64))
    }
  }

  pureTest("Schema fingerprint64 should fingerprint the canonical form encoded as UTF-8") {
    val name = "Caf\u00e9"
    val symbol = "\u4e2d"
    val schema = Schema.Enum(Schema.Name(name), Vector(symbol))

    expect.eql(s"""{"name":"$name","type":"enum","symbols":["$symbol"]}""", schema.canonicalForm) &&
    expect.eql(8452511162706578186L, schema.fingerprint64)
  }
}

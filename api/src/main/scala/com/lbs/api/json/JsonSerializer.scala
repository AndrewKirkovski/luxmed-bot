package com.lbs.api.json

import com.lbs.api.json.model.*
import com.lbs.api.json.model.JsonCodecs.given
import com.typesafe.scalalogging.StrictLogging
import io.circe.*
import io.circe.parser.*
import io.circe.syntax.*

object JsonSerializer extends StrictLogging {

  /** Convert snake_case / PascalCase JSON keys to camelCase before decoding. */
  private def normalizeKey(key: String): String = {
    val camelized = "_([a-zA-Z0-9])".r.replaceAllIn(key, m => m.group(1).toUpperCase)
    if (camelized.nonEmpty) camelized.head.toLower +: camelized.tail else camelized
  }

  private def transformKeys(json: Json): Json =
    json
      .mapObject { obj =>
        JsonObject.fromIterable(obj.toIterable.map { case (k, v) =>
          normalizeKey(k) -> transformKeys(v)
        })
      }
      .mapArray(_.map(transformKeys))

  private[api] def redactSensitiveFields(input: String, sensitive: String => Boolean): Option[String] = {
    def redact(json: Json): Json =
      json.mapObject(obj => JsonObject.fromIterable(obj.toIterable.map { case (key, value) =>
        key -> (if (sensitive(key) && !value.isNull) Json.fromString("<redacted>") else redact(value))
      })).mapArray(_.map(redact))

    parse(input).toOption.map(json => redact(json).spaces2)
  }

  private def decodeError(error: Error, input: String): RuntimeException = {
    val tokenStringField = """(?i)("(?:[^"\\]|\\.)*token(?:[^"\\]|\\.)*"\s*:\s*)("[^"\\]*+(?:\\.[^"\\]*+)*+(?:"|\\?$))""".r
    val safeInput = redactSensitiveFields(input, _.toLowerCase(java.util.Locale.ROOT).contains("token"))
      .getOrElse {
        val prefix = tokenStringField.replaceAllIn(input.take(300), m =>
          java.util.regex.Matcher.quoteReplacement(m.group(1) + "\"<redacted>\"")
        )
        s"$prefix... (${input.length} characters)"
      }
    val safeError = error match {
      case _: ParsingFailure => parse(safeInput).fold(_.toString, _ => "Invalid JSON")
      case _                 => error.toString
    }
    new RuntimeException(s"JSON decode error: $safeError\nInput: $safeInput")
  }

  def extract[T: Decoder](jsonString: String): T =
    parse(jsonString)
      .map(transformKeys)
      .flatMap(_.as[T]) match {
      case Right(value) => value
      case Left(err)    => throw decodeError(err, jsonString)
    }

  def write[T: Encoder](jsonObject: T): String = {
    val json = jsonObject.asJson.spaces2
    json
  }

  object extensions {

    extension (jsonString: String)
      def as[T <: SerializableJsonObject: Decoder]: T = extract[T](jsonString)

      def asList[T <: SerializableJsonObject: Decoder]: List[T] =
        parse(jsonString)
          .map(transformKeys)
          .flatMap(_.as[List[T]]) match {
          case Right(value) => value
          case Left(err)    => throw decodeError(err, jsonString)
        }

    extension [T <: SerializableJsonObject: Encoder](jsonObject: T)
      def asJson: String = write(jsonObject)

  }
}

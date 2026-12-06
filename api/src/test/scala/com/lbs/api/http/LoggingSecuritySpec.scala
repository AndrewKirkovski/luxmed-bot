package com.lbs.api.http

import cats.instances.either.*
import ch.qos.logback.classic.{Level, Logger}
import ch.qos.logback.classic.spi.ILoggingEvent
import ch.qos.logback.core.read.ListAppender
import com.lbs.api.exception.RateLimitedException
import com.lbs.api.json.JsonSerializer
import com.lbs.api.json.JsonSerializer.extensions.*
import com.lbs.api.json.model.{DictionaryCity, LoginResponse, LuxmedErrorsMap, XsrfToken}
import com.lbs.api.json.model.JsonCodecs.given
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import org.slf4j.LoggerFactory
import sttp.client3.*
import sttp.client3.testing.SttpBackendStub
import sttp.model.{Header, StatusCode}

import java.net.HttpCookie
import scala.jdk.CollectionConverters.*

class LoggingSecuritySpec extends AnyFunSuite with Matchers {
  private type ThrowableOr[T] = Either[Throwable, T]

  private val largeHtml = """<html><script>{"token":"secret-value"}</script><body data-reservation="""" +
    ("x" * (500 * 1024)) + """">AFTER_PREVIEW</body></html>"""

  private def withLogs(name: String)(run: ListAppender[ILoggingEvent] => Unit): Unit = {
    val logger = LoggerFactory.getLogger(name).asInstanceOf[Logger]
    val level = logger.getLevel
    val appender = new ListAppender[ILoggingEvent]()
    appender.start()
    logger.setLevel(Level.DEBUG)
    logger.addAppender(appender)
    try run(appender)
    finally {
      logger.setLevel(level)
      logger.detachAppender(appender)
      appender.stop()
    }
  }

  test("token and response string representations redact values and retain field names") {
    val access = "SYNTHETIC_ACCESS_1"
    val refresh = "SYNTHETIC_REFRESH_2"
    val jwt = "SYNTHETIC_JWT_3"
    val xsrf = "SYNTHETIC_XSRF_4"
    val cookie = "SYNTHETIC_COOKIE_5"
    val cookies = Seq(new HttpCookie("session", cookie))
    val login = LoginResponse(access, 600, refresh, "Bearer")
    val outputs = Seq(
      XsrfToken(xsrf, cookies).toString,
      Session(access, "Bearer", jwt, cookies).toString,
      login.toString,
      LuxmedResponse(s"$access $xsrf", 200, cookies, Map("Set-Cookie" -> cookie)).toString,
      LuxmedResponse(login, 200, cookies).toString
    )
    outputs.foreach { output =>
      Seq(access, refresh, jwt, xsrf, cookie).foreach(value => output should not include value)
    }
    outputs.head shouldBe "XsrfToken(token=<redacted>, cookies=<1 redacted>)"
    outputs(1) should include("accessToken=<redacted>")
    outputs(1) should include("jwtToken=<redacted>")
    outputs(2) should include("refreshToken=<redacted>")
    outputs(3) should include("body=<redacted>, code=200")
    outputs(3) should include("headers=<1 redacted>")
  }

  test("HTTP logs mask sensitive headers, query fields and form fields without changing the request") {
    val keys = Seq("Cookie", "Authorization", "Set-Cookie", "X-Token", "X-Secret", "X-Session")
    val values = keys.indices.map(i => s"SYNTHETIC_HEADER_$i")
    val request = keys.zip(values).foldLeft(
      basicRequest.post(uri"https://example.com/api?sessionId=SYNTHETIC_QUERY&city=Warsaw")
        .body("password=SYNTHETIC_PASSWORD&customToken=SYNTHETIC_FORM&city=Warsaw").response(asStringAlways)
    ) { case (req, (key, value)) => req.header(key, value) }
    given backend: SttpBackend[Identity, Any] = SttpBackendStub.synchronous
      .whenRequestMatches { sent =>
        keys.zip(values).foreach { case (key, value) => sent.headers.find(_.name == key).get.value shouldBe value }
        sent.body shouldBe request.body
        sent.uri shouldBe request.uri
        true
      }
      .thenRespond(Response.ok("SYNTHETIC_RESPONSE_TOKEN").copy(
        headers = Seq(Header("Set-Cookie", "session=SYNTHETIC_RESPONSE_COOKIE"))
      ))

    withLogs("com.lbs.api.http") { appender =>
      val result: ThrowableOr[LuxmedResponse[String]] = request.invoke
      result.toOption.get.body shouldBe "SYNTHETIC_RESPONSE_TOKEN"
      val messages = appender.list.asScala.map(_.getFormattedMessage)
      messages.count(_.startsWith("Sending request:")) shouldBe 1
      messages.count(_.startsWith("Received response:")) shouldBe 1
      val logs = messages.mkString("\n")
      (values ++ Seq("SYNTHETIC_QUERY", "SYNTHETIC_PASSWORD", "SYNTHETIC_FORM",
        "SYNTHETIC_RESPONSE_TOKEN", "SYNTHETIC_RESPONSE_COOKIE")).foreach(value => logs should not include value)
      keys.foreach(key => logs should include(key))
      logs should include("Warsaw")
    }
  }

  test("HTTP logs mask sensitive JSON fields inside nested objects and arrays") {
    val body = """{"Token":"SYNTHETIC_JSON_TOKEN","items":[{"cookie":"SYNTHETIC_JSON_COOKIE","clientSecret":"SYNTHETIC_JSON_SECRET","sessionId":"SYNTHETIC_JSON_SESSION","city":"Warsaw"}]}"""
    given backend: SttpBackend[Identity, Any] = SttpBackendStub.synchronous.whenAnyRequest.thenRespond("ok")
    withLogs("com.lbs.api.http") { appender =>
      val result: ThrowableOr[LuxmedResponse[String]] =
        basicRequest.post(uri"https://example.com/api").body(body).response(asStringAlways).invoke
      result.isRight shouldBe true
      val logs = appender.list.asScala.map(_.getFormattedMessage).mkString("\n")
      logs should include("Sending request:")
      logs should not include "SYNTHETIC_JSON_"
      logs should include("Warsaw")
    }
  }

  test("429 responses still take precedence over portal errors and preserve Retry-After") {
    given backend: SttpBackend[Identity, Any] = SttpBackendStub.synchronous.whenAnyRequest.thenRespond(
      Response.ok("""{"errors":[{"message":"Invalid login or password"}]}""").copy(
        code = StatusCode.TooManyRequests, headers = Seq(Header("rEtRy-AfTeR", "1800"))
      )
    )
    val result: ThrowableOr[LuxmedResponse[String]] =
      basicRequest.get(uri"https://example.com/api").response(asStringAlways).invoke
    val error = result.swap.toOption.get
    error shouldBe a[RateLimitedException]
    error.asInstanceOf[RateLimitedException].retryAfter shouldBe Some("1800")
  }

  test("JSON serialization retains token values in the output without logging request bodies") {
    withLogs("com.lbs.api.json.JsonSerializer") { appender =>
      val json = JsonSerializer.write(LoginResponse("SYNTHETIC_WRITE_TOKEN", 600, "SYNTHETIC_REFRESH", "Bearer"))
      json should include("SYNTHETIC_WRITE_TOKEN")
      appender.list.asScala.filter(_.getLevel.isGreaterOrEqual(Level.INFO)) shouldBe empty
    }
  }

  test("JSON decode errors retain input and null fields but redact token values") {
    val input = """{"id":null,"name":"Warsaw","access_token":"SYNTHETIC_DECODE_TOKEN"}"""
    val error = intercept[RuntimeException] { JsonSerializer.extract[DictionaryCity](input) }
    val listError = intercept[RuntimeException] { s"[$input]".asList[DictionaryCity] }
    Seq(error, listError).foreach { ex =>
      ex.getMessage should include("Input:")
      ex.getMessage should include("\"id\" : null")
      ex.getMessage should include("Warsaw")
      ex.getMessage should include("access_token")
      ex.getMessage should not include "SYNTHETIC_DECODE_TOKEN"
    }
  }

  test("malformed JSON errors redact complete and unfinished token strings while retaining input") {
    Seq(
      """{"id":null,"access_token":"SYNTHETIC_MALFORMED_TOKEN",bad}""",
      """{"id":null,"access_token":"SYNTHETIC_MALFORMED_TOKEN"""
    ).foreach { input =>
      val error = intercept[RuntimeException] { JsonSerializer.extract[DictionaryCity](input) }
      error.getMessage should include("Input:")
      error.getMessage should include("\"id\":null")
      error.getMessage should include("access_token")
      error.getMessage should include("<redacted>")
      error.getMessage should not include "SYNTHETIC_MALFORMED_TOKEN"
    }
  }

  test("malformed JSON errors redact token fields overlapping a non-sensitive pair") {
    val input = """{"label":"access_token":"SECRET",bad}"""
    val error = intercept[RuntimeException] { input.as[LuxmedErrorsMap] }
    error.getMessage should include("\"access_token\":\"<redacted>\"")
    error.getMessage should not include "SECRET"
  }

  test("large HTML decode errors redact tokens and limit the input preview to 300 characters") {
    val error = intercept[RuntimeException] { largeHtml.as[LuxmedErrorsMap] }
    val preview = largeHtml.take(300).replace("secret-value", "<redacted>")
    error.getMessage.split("\nInput: ", 2).last shouldBe s"$preview... (${largeHtml.length} characters)"
    error.getMessage should not include "secret-value"
    error.getMessage should not include ("x" * 301)
    error.getMessage should not include "AFTER_PREVIEW"
  }

  test("successful large HTML responses do not produce a LuxMed error") {
    given backend: SttpBackend[Identity, Any] = SttpBackendStub.synchronous.whenAnyRequest.thenRespond(largeHtml)
    val result: ThrowableOr[LuxmedResponse[String]] =
      basicRequest.get(uri"https://example.com/NewPortal/Page/Reservation").response(asStringAlways).invoke
    result.isRight shouldBe true
    result.toOption.get.code shouldBe 200
    result.toOption.get.body shouldBe largeHtml
  }

  test("malformed JSON previews redact token values cut off at character 300") {
    Seq(
      (" " * 280) + """{"ToKeN":"secret-value","id":null,bad}""",
      (" " * 281) + """{"ToKeN":"secret-v\"alue","id":null,bad}"""
    ).foreach { input =>
      val error = intercept[RuntimeException] { input.as[LuxmedErrorsMap] }
      error.getMessage should include("\"ToKeN\":\"<redacted>\"")
      error.getMessage should not include "secret"
      error.getMessage should include(s"... (${input.length} characters)")
    }
  }
}

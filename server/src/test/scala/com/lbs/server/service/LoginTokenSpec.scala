package com.lbs.server.service

import ch.qos.logback.classic.{Level, Logger}
import ch.qos.logback.classic.spi.ILoggingEvent
import ch.qos.logback.core.read.ListAppender
import com.lbs.api.LuxmedApi
import com.lbs.api.http.{LuxmedResponse, Session}
import com.lbs.api.json.model.LoginResponse
import com.lbs.server.ThrowableOr
import com.lbs.server.exception.LoginTokenNotFoundException
import org.jasypt.util.text.TextEncryptor
import org.mockito.ArgumentMatchers.{any, anyString}
import org.mockito.Mockito.{mock, times, verify, when}
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import org.slf4j.LoggerFactory
import org.springframework.test.util.ReflectionTestUtils

import java.net.HttpCookie
import scala.jdk.CollectionConverters.*

class LoginTokenSpec extends AnyFunSuite with Matchers {
  private val message = "The LuxMed portal authorization token was not found after login."

  private def page(withToken: Boolean): LuxmedResponse[String] = {
    val cookies = if (withToken) Seq(new HttpCookie("Authorization-Token", "SYNTHETIC_PORTAL")) else Nil
    LuxmedResponse("SYNTHETIC_RESERVATION_BODY", 200, cookies)
  }

  private def fixture(first: LuxmedResponse[String], second: LuxmedResponse[String]) = {
    val api = mock(classOf[LuxmedApi[ThrowableOr]])
    val encryptor = mock(classOf[TextEncryptor])
    val service = new ApiService
    ReflectionTestUtils.setField(service, "luxmedApi", api)
    ReflectionTestUtils.setField(service, "textEncryptor", encryptor)
    when(encryptor.decrypt("SYNTHETIC_ENCRYPTED_PASSWORD")).thenReturn("SYNTHETIC_PASSWORD")
    val login = LoginResponse("SYNTHETIC_ACCESS", 600, "SYNTHETIC_REFRESH", "Bearer")
    when(api.login(anyString(), anyString(), anyString()))
      .thenReturn(Right(LuxmedResponse(login, 200, Seq(new HttpCookie("session", "SYNTHETIC_COOKIE")))))
    when(api.loginToApp(any[Session]()))
      .thenReturn(Right(LuxmedResponse("SYNTHETIC_LOGIN_BODY", 200, Nil)))
    when(api.getReservationPage(any[Session](), any[Seq[HttpCookie]]()))
      .thenReturn(Right(first), Right(second))
    (service, api)
  }

  private def withLogs(check: ListAppender[ILoggingEvent] => Unit): Unit = {
    val logger = LoggerFactory.getLogger(classOf[ApiService]).asInstanceOf[Logger]
    val level = logger.getLevel
    val appender = new ListAppender[ILoggingEvent]()
    appender.start()
    logger.setLevel(Level.DEBUG)
    logger.addAppender(appender)
    try check(appender)
    finally {
      logger.setLevel(level)
      logger.detachAppender(appender)
      appender.stop()
    }
  }

  test("missing portal token on both attempts returns a safe failure instead of an OAuth session") {
    val (service, api) = fixture(page(false), page(false))
    withLogs { appender =>
      val result = service.fullLogin("SYNTHETIC_USERNAME", "SYNTHETIC_ENCRYPTED_PASSWORD")
      result match {
        case Left(error: LoginTokenNotFoundException) =>
          error.getMessage shouldBe message
          error.getCause shouldBe null
          error.toString should not include "SYNTHETIC_"
        case other => fail(s"Expected LoginTokenNotFoundException, got $other")
      }
      val events = appender.list.asScala.toSeq
      events.filter(_.getLevel == Level.WARN).map(_.getFormattedMessage) shouldBe Seq(message, message)
      events.foreach { event =>
        event.getFormattedMessage should not include "SYNTHETIC_"
        event.getThrowableProxy shouldBe null
      }
      events.exists(_.getFormattedMessage.contains("Login successful")) shouldBe false
    }
    verify(api, times(2)).login(anyString(), anyString(), anyString())
    verify(api, times(2)).getReservationPage(any[Session](), any[Seq[HttpCookie]]())
  }

  test("missing portal token retries once and accepts a cookie on the second attempt") {
    val (service, api) = fixture(page(false), page(true))
    withLogs { appender =>
      val session = service.fullLogin("SYNTHETIC_USERNAME", "SYNTHETIC_ENCRYPTED_PASSWORD").toOption.get
      session.accessToken shouldBe "SYNTHETIC_ACCESS"
      session.jwtToken shouldBe "SYNTHETIC_PORTAL"
      appender.list.asScala.filter(_.getLevel == Level.WARN).map(_.getFormattedMessage).toSeq shouldBe Seq(message)
    }
    verify(api, times(2)).login(anyString(), anyString(), anyString())
  }

  test("a portal token cookie on the first attempt preserves the session and skips retry") {
    val response = page(true)
    val (service, api) = fixture(response, response)
    withLogs { appender =>
      val session = service.fullLogin("SYNTHETIC_USERNAME", "SYNTHETIC_ENCRYPTED_PASSWORD").toOption.get
      session.accessToken shouldBe "SYNTHETIC_ACCESS"
      session.tokenType shouldBe "Bearer"
      session.jwtToken shouldBe "SYNTHETIC_PORTAL"
      session.cookies.find(_.getName == "Authorization-Token").map(_.getValue) shouldBe Some("SYNTHETIC_PORTAL")
      appender.list.asScala.filter(_.getLevel == Level.WARN) shouldBe empty
    }
    verify(api, times(1)).login(anyString(), anyString(), anyString())
  }
}

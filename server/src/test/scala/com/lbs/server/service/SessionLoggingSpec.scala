package com.lbs.server.service

import ch.qos.logback.classic.{Level, Logger}
import ch.qos.logback.classic.spi.ILoggingEvent
import ch.qos.logback.core.read.ListAppender
import com.lbs.api.http.Session
import com.lbs.api.json.model.XsrfToken
import com.lbs.server.ThrowableOr
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import org.slf4j.LoggerFactory

import java.net.HttpCookie
import scala.jdk.CollectionConverters.*

class SessionLoggingSpec extends AnyFunSuite with Matchers {
  test("session calls log the call name and outcome without result payloads or exceptions") {
    class Service extends SessionSupport {
      protected def dataService: DataService = throw new AssertionError("Unexpected credential lookup")
      def fullLogin(username: String, password: String, secondAttempt: Boolean): ThrowableOr[Session] =
        throw new AssertionError("Unexpected login")
      def getXsrfToken(result: ThrowableOr[XsrfToken]): ThrowableOr[XsrfToken] = withSession(1)(_ => result)
      def getSession: ThrowableOr[Session] = withSession(1)(session => Right(session))
      def getPayload: ThrowableOr[String] = withSession(1)(_ => Right("SYNTHETIC_RESULT"))
    }
    val service = new Service
    val cookie = new HttpCookie("session", "SYNTHETIC_COOKIE")
    val session = Session("SYNTHETIC_ACCESS", "Bearer", "SYNTHETIC_JWT", Seq(cookie))
    val token = XsrfToken("SYNTHETIC_XSRF", Seq(cookie))
    service.addSession(1, session)
    val logger = LoggerFactory.getLogger(classOf[Service]).asInstanceOf[Logger]
    val level = logger.getLevel
    val appender = new ListAppender[ILoggingEvent]()
    appender.start()
    logger.setLevel(Level.DEBUG)
    logger.addAppender(appender)
    try {
      service.getXsrfToken(Right(token)) shouldBe Right(token)
      service.getXsrfToken(Left(new RuntimeException("SYNTHETIC_ERROR"))).isLeft shouldBe true
      service.getSession shouldBe Right(session)
      service.getPayload shouldBe Right("SYNTHETIC_RESULT")
      val messages = appender.list.asScala.map(_.getFormattedMessage)
      messages should have size 4
      messages.head should include("[getXsrfToken]")
      messages.head should include("outcome: Right")
      messages(1) should include("outcome: Left")
      messages(2) should include("[getSession]")
      messages(3) should include("[getPayload]")
      messages.foreach(message => message should not include "SYNTHETIC_")
      appender.list.asScala.foreach(event => event.getThrowableProxy shouldBe null)
    } finally {
      logger.setLevel(level)
      logger.detachAppender(appender)
      appender.stop()
    }
  }
}

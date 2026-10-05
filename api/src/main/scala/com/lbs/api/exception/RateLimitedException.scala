package com.lbs.api.exception

import java.time.LocalDateTime
import java.time.format.{DateTimeFormatter, DateTimeFormatterBuilder, ResolverStyle}
import java.time.temporal.ChronoField
import java.util.Locale
import scala.util.Try

final class RateLimitedException(header: Option[String]) extends ApiException(RateLimitedException.Message) {
  val retryAfter: Option[String] = header.flatMap(RateLimitedException.validRetryAfter)
}

object RateLimitedException {
  val Message = "LuxMed request rate limit exceeded. Try again later."
  private val httpDates = Seq(
    DateTimeFormatter.ofPattern("EEE, dd MMM uuuu HH:mm:ss 'GMT'", Locale.US),
    new DateTimeFormatterBuilder().appendPattern("EEEE, dd-MMM-")
      .appendValueReduced(ChronoField.YEAR, 2, 2, 1970)
      .appendPattern(" HH:mm:ss 'GMT'").toFormatter(Locale.US),
    DateTimeFormatter.ofPattern("EEE MMM d HH:mm:ss uuuu", Locale.US)
  ).map(_.withResolverStyle(ResolverStyle.STRICT))

  def validRetryAfter(value: String): Option[String] = {
    val header = value.trim
    if (header.matches("[0-9]+")) Some(header)
    else {
      val normalized = header.replaceAll(" +", " ")
      Option.when(httpDates.exists(format => Try(LocalDateTime.parse(normalized, format)).isSuccess))(header)
    }
  }
}

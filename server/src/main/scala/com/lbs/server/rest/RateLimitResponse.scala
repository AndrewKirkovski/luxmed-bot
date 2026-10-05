package com.lbs.server.rest

import com.lbs.api.exception.RateLimitedException
import org.springframework.http.{HttpHeaders, HttpStatus, ResponseEntity}

private[rest] object RateLimitResponse {
  def apply(ex: RateLimitedException): ResponseEntity[ApiResponse[Nothing]] = {
    val response = ResponseEntity.status(HttpStatus.TOO_MANY_REQUESTS)
    ex.retryAfter.foreach(value => response.header(HttpHeaders.RETRY_AFTER, value))
    response.body(ApiResponse.fail(RateLimitedException.Message))
  }
}

package com.lbs.server.rest

import com.lbs.api.exception.{InvalidLoginOrPasswordException, RateLimitedException}
import com.lbs.server.service.ApiService
import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Test
import org.mockito.Mockito.{mock, when}
import org.mockito.invocation.InvocationOnMock
import org.jasypt.util.text.TextEncryptor
import org.springframework.http.HttpHeaders
import org.springframework.test.web.servlet.request.MockMvcRequestBuilders.get
import org.springframework.test.web.servlet.setup.MockMvcBuilders
import org.springframework.test.util.ReflectionTestUtils
import tools.jackson.databind.json.JsonMapper
import tools.jackson.module.scala.DefaultScalaModule
import org.springframework.http.converter.json.JacksonJsonHttpMessageConverter

class RateLimitRestSpec {
  @Test
  def returnedAndThrownRateLimitsKeepCompatibleBodyAndValidatedHeader(): Unit = {
    for (header <- Seq(None, Some("0"), Some("60"), Some("1800"), Some("Tue, 06 Oct 2026 12:00:00 GMT"),
        Some("broken"), Some("-1"), Some("Tue, 31 Feb 2026 12:00:00 GMT"));
        thrown <- Seq(false, true)) {
      val api = mock(classOf[ApiService])
      val error = new RateLimitedException(header)
      if (thrown) when(api.getAllCities(1L)).thenAnswer((_: InvocationOnMock) => throw error)
      else when(api.getAllCities(1L)).thenReturn(Left(error))
      val controller = new LuxmedRestController()
      ReflectionTestUtils.setField(controller, "apiService", api)
      val mapper = JsonMapper.builder().addModule(DefaultScalaModule).build()
      val mvc = MockMvcBuilders.standaloneSetup(controller)
        .setControllerAdvice(new RestExceptionHandler())
        .setMessageConverters(new JacksonJsonHttpMessageConverter(mapper)).build()
      val response = mvc.perform(get("/api/v1/accounts/1/cities")).andReturn().getResponse
      assertEquals(429, response.getStatus)
      val body = mapper.readTree(response.getContentAsString)
      assertFalse(body.get("success").asBoolean())
      assertEquals(RateLimitedException.Message, body.get("error").asString())
      assertEquals(error.retryAfter.orNull, response.getHeader(HttpHeaders.RETRY_AFTER))
    }
  }

  @Test
  def loginRateLimitRetainsStatusAndHeader(): Unit = {
    val api = mock(classOf[ApiService])
    val encryptor = mock(classOf[TextEncryptor])
    val controller = new LuxmedRestController()
    ReflectionTestUtils.setField(controller, "apiService", api)
    ReflectionTestUtils.setField(controller, "textEncryptor", encryptor)
    when(encryptor.encrypt("fixture")).thenReturn("encrypted-fixture")
    when(api.fullLogin("fixture-user", "encrypted-fixture"))
      .thenReturn(Left(new RateLimitedException(Some("1800"))))
    val response = controller.login(LoginRequest("fixture-user", "fixture", "fixture-chat"))
    assertEquals(429, response.getStatusCode.value())
    assertEquals("1800", response.getHeaders.getFirst(HttpHeaders.RETRY_AFTER))
    assertEquals(Some(RateLimitedException.Message), response.getBody.asInstanceOf[ApiResponse[Nothing]].error)
  }

  @Test
  def successfulAuthenticationAndGenericResultsRetainTheirStatus(): Unit = {
    val api = mock(classOf[ApiService])
    val controller = new LuxmedRestController()
    ReflectionTestUtils.setField(controller, "apiService", api)
    when(api.getAllCities(1L)).thenReturn(Right(Nil))
    assertEquals(200, controller.getCities(1L).getStatusCode.value())
    when(api.getAllCities(1L)).thenReturn(Left(new InvalidLoginOrPasswordException))
    assertEquals(401, controller.getCities(1L).getStatusCode.value())
    when(api.getAllCities(1L)).thenReturn(Left(new RuntimeException("Generic failure")))
    assertEquals(500, controller.getCities(1L).getStatusCode.value())
  }
}

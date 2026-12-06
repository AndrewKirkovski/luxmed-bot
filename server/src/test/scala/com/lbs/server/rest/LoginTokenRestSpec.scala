package com.lbs.server.rest

import com.lbs.server.exception.LoginTokenNotFoundException
import com.lbs.server.service.{ApiService, DataService}
import org.jasypt.util.text.TextEncryptor
import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Test
import org.mockito.Mockito.{mock, verifyNoInteractions, when}
import org.springframework.http.MediaType
import org.springframework.http.converter.json.JacksonJsonHttpMessageConverter
import org.springframework.test.util.ReflectionTestUtils
import org.springframework.test.web.servlet.request.MockMvcRequestBuilders.post
import org.springframework.test.web.servlet.setup.MockMvcBuilders
import tools.jackson.databind.json.JsonMapper
import tools.jackson.module.scala.DefaultScalaModule

class LoginTokenRestSpec {
  @Test
  def missingPortalTokenReturnsSafeErrorWithoutSavingCredentials(): Unit = {
    val api = mock(classOf[ApiService])
    val data = mock(classOf[DataService])
    val encryptor = mock(classOf[TextEncryptor])
    val controller = new LuxmedRestController()
    ReflectionTestUtils.setField(controller, "apiService", api)
    ReflectionTestUtils.setField(controller, "dataService", data)
    ReflectionTestUtils.setField(controller, "textEncryptor", encryptor)
    when(encryptor.encrypt("SYNTHETIC_PASSWORD")).thenReturn("SYNTHETIC_ENCRYPTED_PASSWORD")
    when(api.fullLogin("SYNTHETIC_USERNAME", "SYNTHETIC_ENCRYPTED_PASSWORD"))
      .thenReturn(Left(new LoginTokenNotFoundException))
    val mapper = JsonMapper.builder().addModule(DefaultScalaModule).build()
    val mvc = MockMvcBuilders.standaloneSetup(controller)
      .setMessageConverters(new JacksonJsonHttpMessageConverter(mapper)).build()
    val response = mvc.perform(post("/api/v1/login").contentType(MediaType.APPLICATION_JSON)
      .content("""{"username":"SYNTHETIC_USERNAME","password":"SYNTHETIC_PASSWORD","chatId":"SYNTHETIC_CHAT"}"""))
      .andReturn().getResponse
    assertEquals(500, response.getStatus)
    val body = mapper.readTree(response.getContentAsString)
    assertFalse(body.get("success").asBoolean())
    assertEquals("The LuxMed portal authorization token was not found after login.", body.get("error").asString())
    assertFalse(response.getContentAsString.contains("SYNTHETIC_"))
    verifyNoInteractions(data)
  }
}

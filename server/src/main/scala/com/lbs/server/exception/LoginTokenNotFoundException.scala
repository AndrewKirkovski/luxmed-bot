package com.lbs.server.exception

final class LoginTokenNotFoundException extends Exception(LoginTokenNotFoundException.Message)

object LoginTokenNotFoundException {
  val Message = "The LuxMed portal authorization token was not found after login."
}

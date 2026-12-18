package com.webforj.bbj.security.authenticationservice;

import static com.webforj.bbj.security.SignInFixture.PASSWORD;
import static com.webforj.bbj.security.SignInFixture.createChallengeFailure;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.times;

import com.webforj.bbj.security.BBjAdminFailure;
import com.webforj.bbj.security.BBjAdminFailure.Kind;
import com.webforj.bbj.security.SignInFixture;
import com.webforj.bbj.security.model.BBjTwoFactorChallenge;
import com.webforj.bbj.security.model.BBjTwoFactorMethod;
import java.time.Instant;
import java.util.List;
import java.util.logging.SimpleFormatter;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.EnumSource;
import org.junit.jupiter.params.provider.NullSource;
import org.junit.jupiter.params.provider.ValueSource;

class BBjAuthenticationServicePasswordResetTest {
  private static final String REDIRECT_URL = "https://app.example.com/reset";
  private final SignInFixture fixture = new SignInFixture();

  @AfterEach
  void tearDown() {
    fixture.close();
  }

  @Test
  void shouldRefuseNullUserName() {
    String userName = null;

    assertThrows(NullPointerException.class, () -> fixture.requestPasswordReset(userName));
  }

  @ParameterizedTest
  @NullSource
  @ValueSource(strings = REDIRECT_URL)
  void shouldHandTheConfiguredRedirectUrlToTheGateway(String redirectUrl) {
    fixture.properties.setPasswordResetRedirectUrl(redirectUrl);

    boolean accepted = fixture.requestPasswordReset("alice");

    assertTrue(accepted);
    fixture.verifyRequestPasswordReset(times(1), "alice", redirectUrl);
    assertEquals(List.of(), fixture.getWarnings());
  }

  @ParameterizedTest
  @EnumSource(Kind.class)
  void shouldGiveFalseOnFailure(Kind kind) {
    fixture.setPasswordResetFailure("alice", null, new BBjAdminFailure(kind, "no"));

    assertFalse(fixture.requestPasswordReset("alice"));
  }

  @Test
  void shouldLogTheWarningWhenTheRequestIsUnavailable() {
    fixture.setPasswordResetFailure("alice", null,
        new BBjAdminFailure(Kind.UNAVAILABLE, "not served"));

    fixture.requestPasswordReset("alice");

    assertEquals(
        List.of("The BBj Admin API could not accept the password reset request: not served"),
        fixture.getWarnings());
  }

  @ParameterizedTest
  @EnumSource(Kind.class)
  void shouldLogOneWarningOfTheResetForEveryKind(Kind kind) {
    fixture.setPasswordResetFailure("alice", null, new BBjAdminFailure(kind, "not served"));

    fixture.requestPasswordReset("alice");

    assertEquals(
        List.of("The BBj Admin API could not accept the password reset request: not served"),
        fixture.getWarnings());
  }

  @Test
  void shouldGiveFalseAndLogTheWarningWhenTheGatewayThrowsOtherwise() {
    fixture.setPasswordResetFailure("alice", null, new IllegalStateException("boom"));

    boolean accepted = fixture.requestPasswordReset("alice");

    assertFalse(accepted);
    assertEquals(List.of("The BBj Admin API could not accept the password reset request: "
        + "The Admin API call could not be completed"), fixture.getWarnings());
  }

  @ParameterizedTest
  @ValueSource(booleans = {true, false})
  void shouldKeepTheSignInAndThePendingChallenge(boolean accepted) {
    fixture.whenOpenSession("alice", PASSWORD).thenReturn(fixture.session);
    fixture.login("alice", PASSWORD);
    BBjTwoFactorChallenge challenge = new BBjTwoFactorChallenge(BBjTwoFactorMethod.EMAIL,
        Instant.parse("2026-01-01T12:05:00Z"), 5);
    fixture.whenOpenSession("bob", PASSWORD)
        .thenThrow(createChallengeFailure("chl-abc-123", challenge));
    fixture.login("bob", PASSWORD);
    if (!accepted) {
      fixture.setPasswordResetFailure("alice", null,
          new BBjAdminFailure(Kind.UNAVAILABLE, "not served"));
    }

    assertEquals(accepted, fixture.requestPasswordReset("alice"));
    assertSame(fixture.principal, fixture.currentUser().orElseThrow());
    assertSame(challenge, fixture.getStoredChallenge().orElseThrow());
  }

  @Test
  void shouldKeepTheUserNameOutOfEveryLogRecord() {
    fixture.setPasswordResetFailure("alice", null, new IllegalStateException("alice " + PASSWORD));

    fixture.requestPasswordReset("alice");

    SimpleFormatter formatter = new SimpleFormatter();
    assertTrue(fixture.records.stream().map(formatter::format)
        .noneMatch(it -> it.contains("alice") || it.contains(PASSWORD)));
  }
}

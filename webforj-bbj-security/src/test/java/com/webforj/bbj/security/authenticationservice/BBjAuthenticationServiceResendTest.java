package com.webforj.bbj.security.authenticationservice;

import static com.webforj.bbj.security.SignInFixture.PASSWORD;
import static com.webforj.bbj.security.SignInFixture.createChallengeFailure;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verifyNoInteractions;

import com.webforj.bbj.security.BBjAdminFailure;
import com.webforj.bbj.security.BBjAdminFailure.Kind;
import com.webforj.bbj.security.SignInFixture;
import com.webforj.bbj.security.model.BBjLoginStatus;
import com.webforj.bbj.security.model.BBjTwoFactorChallenge;
import com.webforj.bbj.security.model.BBjTwoFactorMethod;
import java.time.Instant;
import java.util.List;
import java.util.Optional;
import java.util.logging.SimpleFormatter;
import java.util.stream.Stream;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.MethodSource;

class BBjAuthenticationServiceResendTest {
  private static final String CHALLENGE_TOKEN = "chl-abc-123";
  private static final Instant EXPIRES_AT = Instant.parse("2026-01-01T12:05:00Z");
  private final SignInFixture fixture = new SignInFixture();
  private final BBjTwoFactorChallenge challenge =
      new BBjTwoFactorChallenge(BBjTwoFactorMethod.EMAIL, EXPIRES_AT, 5);

  @AfterEach
  void tearDown() {
    fixture.close();
  }

  @Test
  void shouldGiveCodeExpiredAndCallNoGatewayWhenNothingIsPending() {
    BBjLoginStatus status = fixture.resendCode();

    assertEquals(BBjLoginStatus.CODE_EXPIRED, status);
    verifyNoInteractions(fixture.gateway);
  }

  @Test
  void shouldSendTheChallengeTokenAndKeepTheChallenge() {
    startPending();

    BBjLoginStatus status = fixture.resendCode();

    assertEquals(BBjLoginStatus.TWO_FACTOR_REQUIRED, status);
    fixture.verifyResendCode(times(1), CHALLENGE_TOKEN);
    assertSame(challenge, fixture.getStoredChallenge().orElseThrow());
    assertEquals(List.of(), fixture.getWarnings());
  }

  @Test
  void shouldEndTheChallengeWhenTheServerEndedIt() {
    startPending();
    fixture.setResendCodeFailure(CHALLENGE_TOKEN,
        new BBjAdminFailure(Kind.CHALLENGE_EXPIRED, "ended"));

    BBjLoginStatus status = fixture.resendCode();

    assertEquals(BBjLoginStatus.CODE_EXPIRED, status);
    assertEquals(Optional.empty(), fixture.getStoredChallenge());
    assertEquals(List.of(), fixture.getWarnings());
  }

  @ParameterizedTest
  @MethodSource("getKeepingFailures")
  void shouldKeepTheChallengeOnOtherFailure(Kind kind, BBjLoginStatus expected) {
    startPending();
    fixture.setResendCodeFailure(CHALLENGE_TOKEN, new BBjAdminFailure(kind, "no"));

    BBjLoginStatus status = fixture.resendCode();

    assertEquals(expected, status);
    assertSame(challenge, fixture.getStoredChallenge().orElseThrow());
  }

  @Test
  void shouldLogTheWarningWhenTheResendIsUnavailable() {
    startPending();
    fixture.setResendCodeFailure(CHALLENGE_TOKEN,
        new BBjAdminFailure(Kind.UNAVAILABLE, "not served"));

    fixture.resendCode();

    assertEquals(List.of("The BBj Admin API could not complete the sign in: not served"),
        fixture.getWarnings());
  }

  @Test
  void shouldReplaceTheChallengeWithTheOneOfTheFailure() {
    startPending();
    BBjTwoFactorChallenge renewed =
        new BBjTwoFactorChallenge(BBjTwoFactorMethod.EMAIL, EXPIRES_AT, 4);
    fixture.setResendCodeFailure(CHALLENGE_TOKEN, createChallengeFailure("chl-new-456", renewed));

    BBjLoginStatus status = fixture.resendCode();

    assertEquals(BBjLoginStatus.TWO_FACTOR_REQUIRED, status);
    assertSame(renewed, fixture.getStoredChallenge().orElseThrow());
    fixture.resendCode();
    fixture.verifyResendCode(times(1), "chl-new-456");
  }

  @Test
  void shouldKeepTheChallengeAndGiveUnavailableWhenTheGatewayThrowsOtherwise() {
    startPending();
    fixture.setResendCodeFailure(CHALLENGE_TOKEN, new IllegalStateException("boom"));

    BBjLoginStatus status = fixture.resendCode();

    assertEquals(BBjLoginStatus.UNAVAILABLE, status);
    assertSame(challenge, fixture.getStoredChallenge().orElseThrow());
    assertEquals(List.of("The BBj Admin API could not complete the sign in: "
        + "The Admin API call could not be completed"), fixture.getWarnings());
  }

  @Test
  void shouldResendTheChallengeKeptInTheServiceWithoutSessionStore() {
    fixture.setStoreAvailable(false);
    startPending();

    BBjLoginStatus status = fixture.resendCode();

    assertEquals(BBjLoginStatus.TWO_FACTOR_REQUIRED, status);
    fixture.verifyResendCode(times(1), CHALLENGE_TOKEN);
  }

  @Test
  void shouldKeepTheTokenAndThePasswordOutOfEveryLogRecord() {
    startPending();
    fixture.setResendCodeFailure(CHALLENGE_TOKEN,
        new IllegalStateException(CHALLENGE_TOKEN + " " + PASSWORD));

    fixture.resendCode();

    SimpleFormatter formatter = new SimpleFormatter();
    assertTrue(fixture.records.stream().map(formatter::format)
        .noneMatch(it -> it.contains(CHALLENGE_TOKEN) || it.contains(PASSWORD)));
  }

  private static Stream<Arguments> getKeepingFailures() {
    return Stream.of(Arguments.of(Kind.THROTTLED, BBjLoginStatus.THROTTLED),
        Arguments.of(Kind.INVALID_CREDENTIALS, BBjLoginStatus.INVALID_CREDENTIALS),
        Arguments.of(Kind.TWO_FACTOR_REQUIRED, BBjLoginStatus.TWO_FACTOR_REQUIRED),
        Arguments.of(Kind.TOKEN_REJECTED, BBjLoginStatus.UNAVAILABLE),
        Arguments.of(Kind.UNAVAILABLE, BBjLoginStatus.UNAVAILABLE));
  }

  private BBjLoginStatus startPending() {
    fixture.whenOpenSession("alice", PASSWORD)
        .thenThrow(createChallengeFailure(CHALLENGE_TOKEN, challenge));

    return fixture.login("alice", PASSWORD);
  }
}

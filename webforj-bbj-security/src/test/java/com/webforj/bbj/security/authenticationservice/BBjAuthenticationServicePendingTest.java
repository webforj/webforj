package com.webforj.bbj.security.authenticationservice;

import static com.webforj.bbj.security.SignInFixture.PASSWORD;
import static com.webforj.bbj.security.SignInFixture.createChallengeFailure;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.clearInvocations;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;

import com.webforj.bbj.security.BBjAdminFailure;
import com.webforj.bbj.security.BBjAdminFailure.Kind;
import com.webforj.bbj.security.SignInFixture;
import com.webforj.bbj.security.model.BBjLoginStatus;
import com.webforj.bbj.security.model.BBjTwoFactorChallenge;
import com.webforj.bbj.security.model.BBjTwoFactorMethod;
import com.webforj.router.history.Location;
import java.time.Instant;
import java.util.List;
import java.util.Optional;
import java.util.function.Consumer;
import java.util.logging.SimpleFormatter;
import java.util.stream.Stream;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Named;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.EnumSource;
import org.junit.jupiter.params.provider.MethodSource;
import org.junit.jupiter.params.provider.ValueSource;

class BBjAuthenticationServicePendingTest {
  private static final String CHALLENGE_TOKEN = "chl-abc-123";
  private static final Instant EXPIRES_AT = Instant.parse("2026-01-01T12:05:00Z");
  private final SignInFixture fixture = new SignInFixture();
  private final BBjTwoFactorChallenge challenge =
      new BBjTwoFactorChallenge(BBjTwoFactorMethod.TOTP, EXPIRES_AT, 5);

  @AfterEach
  void tearDown() {
    fixture.close();
  }

  @Test
  void shouldRefuseNullCode() {
    String code = null;

    assertThrows(NullPointerException.class, () -> fixture.sendCode(code));
  }

  @Test
  void shouldKeepTheChallengeOfTheSignIn() {
    BBjLoginStatus status = startPending();

    assertEquals(BBjLoginStatus.TWO_FACTOR_REQUIRED, status);
    assertSame(challenge, fixture.getStoredChallenge().orElseThrow());
    assertEquals(List.of(), fixture.getWarnings());
  }

  @Test
  void shouldKeepNoChallengeWhenTheFailureCarriesNone() {
    fixture.whenOpenSession("alice", PASSWORD)
        .thenThrow(new BBjAdminFailure(Kind.TWO_FACTOR_REQUIRED, "code required"));

    BBjLoginStatus status = fixture.login("alice", PASSWORD);

    assertEquals(BBjLoginStatus.TWO_FACTOR_REQUIRED, status);
    assertEquals(Optional.empty(), fixture.getStoredChallenge());
    assertEquals(BBjLoginStatus.CODE_EXPIRED, fixture.sendCode("123456"));
  }

  @Test
  void shouldKeepThePasswordNowhere() throws IllegalAccessException {
    startPending();
    fixture.whenCompleteChallenge(CHALLENGE_TOKEN, "111111").thenThrow(createChallengeFailure(
        CHALLENGE_TOKEN, new BBjTwoFactorChallenge(BBjTwoFactorMethod.TOTP, EXPIRES_AT, 4)));
    fixture.sendCode("111111");

    List<Object> kept = fixture.getKeptValues();

    assertTrue(kept.stream().noneMatch(it -> String.valueOf(it).contains(PASSWORD)));
  }

  @Test
  void shouldKeepThePasswordOutOfEveryLogRecord() {
    startPending();
    fixture.whenCompleteChallenge(CHALLENGE_TOKEN, "123456")
        .thenThrow(new BBjAdminFailure(Kind.UNAVAILABLE, "not served"));
    fixture.sendCode("123456");
    fixture.sendCode("123456");

    SimpleFormatter formatter = new SimpleFormatter();
    assertTrue(fixture.records.stream().noneMatch(it -> formatter.format(it).contains(PASSWORD)));
  }

  @Test
  void shouldSendTheChallengeTokenWithTheCode() {
    startPending();
    fixture.whenCompleteChallenge(CHALLENGE_TOKEN, "123456").thenReturn(fixture.session);

    BBjLoginStatus status = fixture.sendCode("123456");

    assertEquals(BBjLoginStatus.AUTHENTICATED, status);
    fixture.verifyCompleteChallenge(times(1), CHALLENGE_TOKEN, "123456");
    verify(fixture.store).saveSession(fixture.session);
    assertSame(fixture.principal, fixture.currentUser().orElseThrow());
    assertEquals(Optional.empty(), fixture.getStoredChallenge());
  }

  @Test
  void shouldGiveCodeExpiredAndCallNoGatewayWhenNothingIsPending() {
    BBjLoginStatus status = fixture.sendCode("123456");

    assertEquals(BBjLoginStatus.CODE_EXPIRED, status);
    verifyNoInteractions(fixture.gateway);
  }

  @Test
  void shouldGiveCodeExpiredAndCallNoGatewayAfterSuccess() {
    startPending();
    fixture.whenCompleteChallenge(CHALLENGE_TOKEN, "123456").thenReturn(fixture.session);
    fixture.sendCode("123456");
    clearInvocations(fixture.gateway);

    BBjLoginStatus status = fixture.sendCode("123456");

    assertEquals(BBjLoginStatus.CODE_EXPIRED, status);
    verifyNoInteractions(fixture.gateway);
  }

  @Test
  void shouldKeepTheChallengeWithTheNewAttemptsAfterRefusedCode() {
    startPending();
    BBjTwoFactorChallenge refused =
        new BBjTwoFactorChallenge(BBjTwoFactorMethod.TOTP, EXPIRES_AT, 4);
    fixture.whenCompleteChallenge(CHALLENGE_TOKEN, "111111")
        .thenThrow(createChallengeFailure(CHALLENGE_TOKEN, refused));
    fixture.whenCompleteChallenge(CHALLENGE_TOKEN, "222222").thenReturn(fixture.session);

    BBjLoginStatus refusedStatus = fixture.sendCode("111111");

    assertEquals(BBjLoginStatus.TWO_FACTOR_REQUIRED, refusedStatus);
    assertSame(refused, fixture.getStoredChallenge().orElseThrow());
    assertEquals(BBjLoginStatus.AUTHENTICATED, fixture.sendCode("222222"));
  }

  @ParameterizedTest
  @MethodSource("getEndingFailures")
  void shouldEndTheChallengeOnFailureOfTheCodeStep(Kind kind, BBjLoginStatus expected) {
    startPending();
    fixture.whenCompleteChallenge(CHALLENGE_TOKEN, "123456")
        .thenThrow(new BBjAdminFailure(kind, "no"));

    BBjLoginStatus status = fixture.sendCode("123456");
    clearInvocations(fixture.gateway);

    assertEquals(expected, status);
    assertEquals(Optional.empty(), fixture.getStoredChallenge());
    assertEquals(BBjLoginStatus.CODE_EXPIRED, fixture.sendCode("123456"));
    verifyNoInteractions(fixture.gateway);
  }

  @ParameterizedTest
  @EnumSource(value = Kind.class, names = {"CHALLENGE_EXPIRED", "THROTTLED"})
  void shouldEndTheCodeStepWithoutWarning(Kind kind) {
    startPending();
    fixture.whenCompleteChallenge(CHALLENGE_TOKEN, "123456")
        .thenThrow(new BBjAdminFailure(kind, "no"));

    fixture.sendCode("123456");

    assertEquals(List.of(), fixture.getWarnings());
  }

  @Test
  void shouldEndTheChallengeWhenTheGatewayThrowsOtherwise() {
    startPending();
    fixture.whenCompleteChallenge(CHALLENGE_TOKEN, "123456")
        .thenThrow(new IllegalStateException("boom"));

    BBjLoginStatus status = fixture.sendCode("123456");

    assertEquals(BBjLoginStatus.UNAVAILABLE, status);
    assertEquals(Optional.empty(), fixture.getStoredChallenge());
  }

  @ParameterizedTest
  @MethodSource("getEndingActions")
  void shouldEndTheChallengeOnAction(Consumer<SignInFixture> action) {
    fixture.whenOpenSession("bob", "other-pw")
        .thenThrow(new BBjAdminFailure(Kind.INVALID_CREDENTIALS, "refused"));
    startPending();
    action.accept(fixture);
    clearInvocations(fixture.gateway);

    BBjLoginStatus status = fixture.sendCode("123456");

    assertEquals(BBjLoginStatus.CODE_EXPIRED, status);
    fixture.verifyCompleteChallenge(never(), CHALLENGE_TOKEN, "123456");
  }

  @Test
  void shouldCompleteTheChallengeAfterReload() {
    startPending();
    fixture.setService(fixture.createBuilder().build());
    fixture.whenCompleteChallenge(CHALLENGE_TOKEN, "123456").thenReturn(fixture.session);

    BBjLoginStatus status = fixture.sendCode("123456");

    assertEquals(BBjLoginStatus.AUTHENTICATED, status);
    fixture.verifyCompleteChallenge(times(1), CHALLENGE_TOKEN, "123456");
  }

  @Test
  void shouldKeepTheChallengeInTheServiceWithoutSessionStore() {
    fixture.setStoreAvailable(false);
    startPending();
    fixture.whenCompleteChallenge(CHALLENGE_TOKEN, "123456").thenReturn(fixture.session);
    assertEquals(Optional.empty(), fixture.getStoredChallenge());

    BBjLoginStatus status = fixture.sendCode("123456");

    assertEquals(BBjLoginStatus.AUTHENTICATED, status);
  }

  @Test
  void shouldGiveUnavailableWhenTheChallengeCannotBeKept() {
    fixture.setSaveChallengeFailure(new IllegalStateException("not kept"));

    BBjLoginStatus status = startPending();

    assertEquals(BBjLoginStatus.UNAVAILABLE, status);
    assertEquals(BBjLoginStatus.CODE_EXPIRED, fixture.sendCode("123456"));
    fixture.verifyCompleteChallenge(never(), CHALLENGE_TOKEN, "123456");
  }

  @Test
  void shouldGiveThePendingChallengeOfTheSignIn() {
    startPending();

    assertSame(challenge, fixture.getPendingChallenge().orElseThrow());
  }

  @Test
  void shouldGiveNoPendingChallengeWhenNothingIsPending() {
    assertEquals(Optional.empty(), fixture.getPendingChallenge());
  }

  @Test
  void shouldGiveThePendingChallengeKeptInTheServiceWithoutSessionStore() {
    fixture.setStoreAvailable(false);
    startPending();

    assertSame(challenge, fixture.getPendingChallenge().orElseThrow());
  }

  @Test
  void shouldKeepTheChallengeTokenOutOfThePendingChallenge() {
    startPending();

    String text = String.valueOf(fixture.getPendingChallenge().orElseThrow());

    assertFalse(text.contains(CHALLENGE_TOKEN));
  }

  @Test
  void shouldOpenTheCodeLocationOfTheConfiguration() {
    fixture.properties.setCodePath("/sign-in/code");

    fixture.openCodeLocation();

    verify(fixture.navigator).accept(new Location("/sign-in/code"));
  }

  @Test
  void shouldOpenNoLocationWhenNoCodePathIsSet() {
    fixture.openCodeLocation();

    verifyNoInteractions(fixture.navigator);
  }

  @ParameterizedTest
  @ValueSource(booleans = {true, false})
  void shouldHaveCodeLocationOnlyWhenCodePathIsSet(boolean set) {
    fixture.properties.setCodePath(set ? "/sign-in/code" : null);

    assertEquals(set, fixture.hasCodeLocation());
  }

  private static Stream<Arguments> getEndingActions() {
    Consumer<SignInFixture> cancel = SignInFixture::clearPending;
    Consumer<SignInFixture> logout = SignInFixture::logout;
    Consumer<SignInFixture> login = it -> it.login("bob", "other-pw");

    return Stream.of(Arguments.of(Named.of("cancelLogin", cancel)),
        Arguments.of(Named.of("logout", logout)), Arguments.of(Named.of("a new login", login)));
  }

  private static Stream<Arguments> getEndingFailures() {
    return Stream.of(Arguments.of(Kind.CHALLENGE_EXPIRED, BBjLoginStatus.CODE_EXPIRED),
        Arguments.of(Kind.THROTTLED, BBjLoginStatus.THROTTLED),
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

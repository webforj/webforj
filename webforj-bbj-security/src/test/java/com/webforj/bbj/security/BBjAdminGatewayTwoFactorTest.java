package com.webforj.bbj.security;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.AdditionalAnswers.delegatesTo;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import com.basis.api.admin.BBjAdminBase;
import com.basis.api.admin.BBjAdminException;
import com.basis.api.admin.BBjAdminFactory;
import com.basis.api.admin.BBjAdminList;
import com.basis.api.admin.BBjAdminTwoFactorChallenge;
import com.basis.api.admin.BBjAdminTwoFactorException;
import com.basis.api.admin.BBjAdminUserPermissions;
import com.typesafe.config.ConfigFactory;
import com.webforj.bbj.security.BBjAdminFailure.Kind;
import com.webforj.bbj.security.model.BBjSession;
import com.webforj.bbj.security.model.BBjTwoFactorChallenge;
import com.webforj.bbj.security.model.BBjTwoFactorMethod;
import java.net.InetAddress;
import java.time.Clock;
import java.time.Instant;
import java.time.ZoneOffset;
import java.util.ArrayList;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.stream.Stream;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Nested;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.MethodSource;
import org.mockito.MockedStatic;

class BBjAdminGatewayTwoFactorTest {
  private static final Instant NOW = Instant.parse("2026-01-01T00:00:00Z");
  private static final String PASSWORD = "pw-secret-1";
  private static final String TOKEN = "tokenvalue1234";
  private static final String CHALLENGE_TOKEN = "chl-secret-7";
  private static final String NEXT_CHALLENGE_TOKEN = "chl-secret-8";
  private static final String CODE = "654321";
  private static final String TRUSTSTORE = "/etc/bbj/admin.p12";
  private static final String TRUSTSTORE_PASSWORD = "store-secret-2";
  private static final String REQUIRED = "BBj Admin API requires a 2-factor code: ";
  private static final String EXPIRED = "BBj Admin API ended the 2-factor challenge: ";
  private static final String THROTTLED = "BBj Admin API blocks 2-factor code checks for now: ";
  private static final String UNAVAILABLE = "BBj Admin API is unavailable: ";
  private static final String REFUSED = "BBj Admin API refused the credentials: ";
  private static final String DETAIL = "BBjAdminTwoFactorException: refused";
  private final Clock clock = Clock.fixed(NOW, ZoneOffset.UTC);
  private MockedStatic<BBjAdminFactory> factory;
  private BBjAdminBase admin;
  private InetAddress loopback;
  private BBjAdminGateway gateway;

  @BeforeEach
  void setUp() throws Exception {
    factory = mockStatic(BBjAdminFactory.class);
    admin = mock(BBjAdminBase.class);
    BBjAdminUserPermissions permissions = mock(BBjAdminUserPermissions.class);
    when(admin.getSingleUserPermissions(TOKEN)).thenReturn(permissions);
    loopback = InetAddress.getByName("127.0.0.1");
    gateway =
        new BBjAdminGateway(new BBjSecurityConfigurationProperties(ConfigFactory.empty()), clock);
  }

  @AfterEach
  void tearDown() {
    factory.close();
  }

  private void setTokenFailure(Throwable failure) {
    factory.when(() -> BBjAdminFactory.getAuthToken(loopback, 2002, false, 10000, "alice", PASSWORD,
        Locale.ENGLISH, null, null, 30L, Map.of())).thenThrow(failure);
  }

  private void setCodeToken(String token) {
    factory.when(() -> BBjAdminFactory.getAuthTokenWithCode(loopback, 2002, false, 10000,
        CHALLENGE_TOKEN, CODE, null, null, 30L, Map.of())).thenReturn(token);
  }

  private void setCodeTokenFailure(Throwable failure) {
    factory.when(() -> BBjAdminFactory.getAuthTokenWithCode(loopback, 2002, false, 10000,
        CHALLENGE_TOKEN, CODE, null, null, 30L, Map.of())).thenThrow(failure);
  }

  private void setResendFailure(Throwable failure) {
    factory.when(
        () -> BBjAdminFactory.resendCode(loopback, 2002, false, 10000, CHALLENGE_TOKEN, null, null))
        .thenThrow(failure);
  }

  private void setAdmin(String token) {
    factory.when(() -> BBjAdminFactory.getBBjAdmin(loopback, 2002, false, 10000, token, null,
        Locale.ENGLISH, null, null)).thenReturn(admin);
  }

  private BBjAdminFailure openFailingSession(Throwable failure) {
    setTokenFailure(failure);

    return assertThrows(BBjAdminFailure.class, () -> gateway.openSession("alice", PASSWORD));
  }

  private BBjAdminFailure completeFailingChallenge(Throwable failure) {
    setCodeTokenFailure(failure);

    return assertThrows(BBjAdminFailure.class,
        () -> gateway.completeChallenge(CHALLENGE_TOKEN, CODE));
  }

  private BBjAdminFailure resendFailingCode(Throwable failure) {
    setResendFailure(failure);

    return assertThrows(BBjAdminFailure.class, () -> gateway.resendCode(CHALLENGE_TOKEN));
  }

  private static BBjAdminTwoFactorException createException(int reason,
      BBjAdminTwoFactorChallenge challenge) {
    return new BBjAdminTwoFactorException("refused", reason, challenge);
  }

  private static BBjAdminTwoFactorChallenge createChallenge(String method) {
    return new BBjAdminTwoFactorChallenge(NEXT_CHALLENGE_TOKEN, method, 300L, 4);
  }

  private static BBjAdminList<String> createGroupNames() {
    return mock(delegatesTo(new ArrayList<>(List.of())));
  }

  private static Stream<Arguments> getReasons() {
    return Stream.of(
        Arguments.of(BBjAdminTwoFactorException.REASON_CODE_REQUIRED, Kind.TWO_FACTOR_REQUIRED,
            REQUIRED),
        Arguments.of(BBjAdminTwoFactorException.REASON_WRONG_CODE, Kind.TWO_FACTOR_REQUIRED,
            REQUIRED),
        Arguments.of(BBjAdminTwoFactorException.REASON_TOO_MANY_ATTEMPTS, Kind.THROTTLED,
            THROTTLED),
        Arguments.of(BBjAdminTwoFactorException.REASON_SIGN_IN_AGAIN, Kind.CHALLENGE_EXPIRED,
            EXPIRED),
        Arguments.of(BBjAdminTwoFactorException.REASON_INVALID_REQUEST, Kind.UNAVAILABLE,
            UNAVAILABLE),
        Arguments.of(BBjAdminTwoFactorException.REASON_EMAIL_FAILED, Kind.UNAVAILABLE, UNAVAILABLE),
        Arguments.of(0, Kind.INVALID_CREDENTIALS, REFUSED),
        Arguments.of(99, Kind.INVALID_CREDENTIALS, REFUSED));
  }

  private static Stream<Arguments> getEndingReasons() {
    return Stream.of(
        Arguments.of(BBjAdminTwoFactorException.REASON_TOO_MANY_ATTEMPTS, Kind.THROTTLED),
        Arguments.of(BBjAdminTwoFactorException.REASON_SIGN_IN_AGAIN, Kind.CHALLENGE_EXPIRED),
        Arguments.of(BBjAdminTwoFactorException.REASON_INVALID_REQUEST, Kind.UNAVAILABLE),
        Arguments.of(BBjAdminTwoFactorException.REASON_EMAIL_FAILED, Kind.UNAVAILABLE),
        Arguments.of(0, Kind.INVALID_CREDENTIALS));
  }

  private static Stream<Arguments> getMethods() {
    return Stream.of(
        Arguments.of(BBjAdminTwoFactorException.REASON_CODE_REQUIRED,
            BBjAdminTwoFactorChallenge.METHOD_TOTP, BBjTwoFactorMethod.TOTP),
        Arguments.of(BBjAdminTwoFactorException.REASON_CODE_REQUIRED,
            BBjAdminTwoFactorChallenge.METHOD_EMAIL, BBjTwoFactorMethod.EMAIL),
        Arguments.of(BBjAdminTwoFactorException.REASON_WRONG_CODE,
            BBjAdminTwoFactorChallenge.METHOD_TOTP, BBjTwoFactorMethod.TOTP),
        Arguments.of(BBjAdminTwoFactorException.REASON_WRONG_CODE,
            BBjAdminTwoFactorChallenge.METHOD_EMAIL, BBjTwoFactorMethod.EMAIL));
  }

  private static Stream<Arguments> getCodeCheckReasons() {
    return Stream.of(
        Arguments.of(BBjAdminTwoFactorException.REASON_TOO_MANY_ATTEMPTS, Kind.THROTTLED),
        Arguments.of(BBjAdminTwoFactorException.REASON_SIGN_IN_AGAIN, Kind.CHALLENGE_EXPIRED),
        Arguments.of(BBjAdminTwoFactorException.REASON_INVALID_REQUEST, Kind.UNAVAILABLE));
  }

  private static Stream<Arguments> getResendReasons() {
    return Stream.of(
        Arguments.of(BBjAdminTwoFactorException.REASON_TOO_MANY_ATTEMPTS, Kind.THROTTLED),
        Arguments.of(BBjAdminTwoFactorException.REASON_SIGN_IN_AGAIN, Kind.CHALLENGE_EXPIRED),
        Arguments.of(BBjAdminTwoFactorException.REASON_INVALID_REQUEST, Kind.UNAVAILABLE),
        Arguments.of(BBjAdminTwoFactorException.REASON_EMAIL_FAILED, Kind.UNAVAILABLE));
  }

  private static Stream<Arguments> getWrappers() {
    BBjAdminTwoFactorChallenge challenge = createChallenge(BBjAdminTwoFactorChallenge.METHOD_EMAIL);

    return Stream.of(
        Arguments.of(new BBjAdminException("outer",
            createException(BBjAdminTwoFactorException.REASON_CODE_REQUIRED, challenge))),
        Arguments.of(new IllegalStateException("outer",
            createException(BBjAdminTwoFactorException.REASON_CODE_REQUIRED, challenge))));
  }

  @Nested
  class SignIn {

    @ParameterizedTest
    @MethodSource("com.webforj.bbj.security.BBjAdminGatewayTwoFactorTest#getReasons")
    void shouldMapTheReasonWithoutChallenge(int reason, Kind kind, String prefix) {
      BBjAdminFailure failure = openFailingSession(createException(reason, null));

      assertEquals(kind, failure.getKind());
      assertEquals(prefix + DETAIL, failure.getMessage());
      assertNull(failure.getPendingChallenge());
    }

    @ParameterizedTest
    @MethodSource("com.webforj.bbj.security.BBjAdminGatewayTwoFactorTest#getEndingReasons")
    void shouldDropTheChallengeOfReasonThatEndsTheCodeStep(int reason, Kind kind) {
      BBjAdminTwoFactorChallenge challenge =
          createChallenge(BBjAdminTwoFactorChallenge.METHOD_EMAIL);

      BBjAdminFailure failure = openFailingSession(createException(reason, challenge));

      assertEquals(kind, failure.getKind());
      assertNull(failure.getPendingChallenge());
    }

    @ParameterizedTest
    @MethodSource("com.webforj.bbj.security.BBjAdminGatewayTwoFactorTest#getMethods")
    void shouldCarryTheConvertedChallenge(int reason, String method,
        BBjTwoFactorMethod expectedMethod) {
      BBjAdminFailure failure =
          openFailingSession(createException(reason, createChallenge(method)));

      assertEquals(Kind.TWO_FACTOR_REQUIRED, failure.getKind());
      assertEquals(REQUIRED + DETAIL, failure.getMessage());
      BBjPendingChallenge pending = failure.getPendingChallenge();
      assertEquals(NEXT_CHALLENGE_TOKEN, pending.getToken());
      BBjTwoFactorChallenge challenge = pending.getChallenge();
      assertEquals(expectedMethod, challenge.getMethod());
      assertEquals(NOW.plusSeconds(300), challenge.getExpiresAt());
      assertEquals(4, challenge.getAttemptsRemaining());
    }

    @Test
    void shouldGiveUnavailableForUnknownMethod() {
      BBjAdminFailure failure = openFailingSession(
          createException(BBjAdminTwoFactorException.REASON_CODE_REQUIRED, createChallenge("sms")));

      assertEquals(Kind.UNAVAILABLE, failure.getKind());
      assertEquals(UNAVAILABLE + DETAIL, failure.getMessage());
      assertNull(failure.getPendingChallenge());
    }

    @ParameterizedTest
    @MethodSource("com.webforj.bbj.security.BBjAdminGatewayTwoFactorTest#getWrappers")
    void shouldFindTheTwoFactorExceptionAmongTheCauses(Throwable wrapped) {
      BBjAdminFailure failure = openFailingSession(wrapped);

      assertEquals(Kind.TWO_FACTOR_REQUIRED, failure.getKind());
      assertEquals(NEXT_CHALLENGE_TOKEN, failure.getPendingChallenge().getToken());
    }

    @Test
    void shouldHideThePasswordAndTheChallengeToken() {
      BBjAdminTwoFactorException exception =
          new BBjAdminTwoFactorException("bad " + PASSWORD + " and " + NEXT_CHALLENGE_TOKEN,
              BBjAdminTwoFactorException.REASON_CODE_REQUIRED,
              createChallenge(BBjAdminTwoFactorChallenge.METHOD_TOTP));

      BBjAdminFailure failure = openFailingSession(exception);

      assertEquals(REQUIRED + "BBjAdminTwoFactorException: bad *** and ***", failure.getMessage());
      assertFalse(failure.toString().contains(NEXT_CHALLENGE_TOKEN));
      assertFalse(failure.getPendingChallenge().toString().contains(NEXT_CHALLENGE_TOKEN));
    }

    @Test
    void shouldNotOpenAnAdminConnection() {
      openFailingSession(createException(BBjAdminTwoFactorException.REASON_CODE_REQUIRED,
          createChallenge(BBjAdminTwoFactorChallenge.METHOD_TOTP)));

      factory.verify(() -> BBjAdminFactory.getBBjAdmin(loopback, 2002, false, 10000, TOKEN, null,
          Locale.ENGLISH, null, null), never());
    }
  }

  @Nested
  class CompleteChallenge {

    @Test
    void shouldReturnTheSessionOfTheIssuedToken() throws Exception {
      setCodeToken(TOKEN);
      setAdmin(TOKEN);
      when(admin.getUser()).thenReturn("Alice");
      when(admin.getSecurityGroupNames()).thenReturn(createGroupNames());

      BBjSession session = gateway.completeChallenge(CHALLENGE_TOKEN, CODE);

      assertEquals("Alice", session.getPrincipal().getUserName());
      assertEquals(TOKEN, session.getToken());
      assertEquals(NOW.plusSeconds(30 * 60), session.getExpiresAt());
      verify(admin, times(1)).release();
    }

    @Test
    void shouldCallTheFactoryWithTheConfiguredValues() throws Exception {
      BBjSecurityConfigurationProperties properties =
          new BBjSecurityConfigurationProperties(ConfigFactory.empty());
      properties.setAdminPort(2003);
      properties.setAdminTimeoutSeconds(7);
      properties.setTokenMinutes(45);
      properties.setAdminSsl(true);
      properties.setAdminTruststore(TRUSTSTORE);
      properties.setAdminTruststorePassword(TRUSTSTORE_PASSWORD);
      BBjAdminGateway configured = new BBjAdminGateway(properties, clock);
      factory
          .when(() -> BBjAdminFactory.getAuthTokenWithCode(loopback, 2003, true, 7000,
              CHALLENGE_TOKEN, CODE, TRUSTSTORE, TRUSTSTORE_PASSWORD, 45L, Map.of()))
          .thenReturn(TOKEN);
      factory.when(() -> BBjAdminFactory.getBBjAdmin(loopback, 2003, true, 7000, TOKEN, null,
          Locale.ENGLISH, TRUSTSTORE, TRUSTSTORE_PASSWORD)).thenReturn(admin);
      when(admin.getUser()).thenReturn("alice");
      when(admin.getSecurityGroupNames()).thenReturn(createGroupNames());

      BBjSession session = configured.completeChallenge(CHALLENGE_TOKEN, CODE);

      assertEquals(NOW.plusSeconds(45 * 60), session.getExpiresAt());
      factory.verify(() -> BBjAdminFactory.getAuthTokenWithCode(loopback, 2003, true, 7000,
          CHALLENGE_TOKEN, CODE, TRUSTSTORE, TRUSTSTORE_PASSWORD, 45L, Map.of()));
      factory.verify(() -> BBjAdminFactory.getBBjAdmin(loopback, 2003, true, 7000, TOKEN, null,
          Locale.ENGLISH, TRUSTSTORE, TRUSTSTORE_PASSWORD));
      factory.verifyNoMoreInteractions();
    }

    @Test
    void shouldCarryTheKeptChallengeAfterWrongCode() {
      BBjAdminFailure failure =
          completeFailingChallenge(createException(BBjAdminTwoFactorException.REASON_WRONG_CODE,
              createChallenge(BBjAdminTwoFactorChallenge.METHOD_EMAIL)));

      assertEquals(Kind.TWO_FACTOR_REQUIRED, failure.getKind());
      BBjTwoFactorChallenge challenge = failure.getPendingChallenge().getChallenge();
      assertEquals(BBjTwoFactorMethod.EMAIL, challenge.getMethod());
      assertEquals(NOW.plusSeconds(300), challenge.getExpiresAt());
      assertEquals(4, challenge.getAttemptsRemaining());
    }

    @ParameterizedTest
    @MethodSource("com.webforj.bbj.security.BBjAdminGatewayTwoFactorTest#getCodeCheckReasons")
    void shouldMapTheReasonOfTheCodeCheck(int reason, Kind kind) {
      BBjAdminFailure failure = completeFailingChallenge(createException(reason, null));

      assertEquals(kind, failure.getKind());
      assertNull(failure.getPendingChallenge());
    }

    @Test
    void shouldHideTheCodeAndBothChallengeTokens() {
      BBjAdminTwoFactorException exception = new BBjAdminTwoFactorException(
          "bad " + CODE + " for " + CHALLENGE_TOKEN + " now " + NEXT_CHALLENGE_TOKEN,
          BBjAdminTwoFactorException.REASON_WRONG_CODE,
          createChallenge(BBjAdminTwoFactorChallenge.METHOD_TOTP));

      BBjAdminFailure failure = completeFailingChallenge(exception);

      assertEquals(REQUIRED + "BBjAdminTwoFactorException: bad *** for *** now ***",
          failure.getMessage());
      assertFalse(failure.toString().contains(CHALLENGE_TOKEN));
    }

    @Test
    void shouldGiveUnavailableForUnresolvableHost() {
      BBjSecurityConfigurationProperties properties =
          new BBjSecurityConfigurationProperties(ConfigFactory.empty());
      properties.setAdminHost("no such host.invalid");
      BBjAdminGateway unresolved = new BBjAdminGateway(properties, clock);

      BBjAdminFailure failure = assertThrows(BBjAdminFailure.class,
          () -> unresolved.completeChallenge(CHALLENGE_TOKEN, CODE));

      assertEquals(Kind.UNAVAILABLE, failure.getKind());
    }

    @Test
    void shouldEndTheIssuedTokenWhenThePrincipalCannotBeRead() throws Exception {
      setCodeToken(TOKEN);
      setAdmin(TOKEN);
      when(admin.getUser())
          .thenThrow(new BBjAdminException("bad " + TOKEN + " " + CODE + " " + CHALLENGE_TOKEN));

      BBjAdminFailure failure = assertThrows(BBjAdminFailure.class,
          () -> gateway.completeChallenge(CHALLENGE_TOKEN, CODE));

      assertEquals(Kind.UNAVAILABLE, failure.getKind());
      assertEquals(UNAVAILABLE + "BBjAdminException: bad *** *** ***", failure.getMessage());
      verify(admin, times(1)).invalidateToken(TOKEN);
      verify(admin, times(2)).release();
    }

    @Test
    void shouldThrowTheOriginalFailureWhenTheIssuedTokenCannotBeEnded() throws Exception {
      setCodeToken(TOKEN);
      setAdmin(TOKEN);
      when(admin.getUser()).thenThrow(new IllegalStateException("boom"));
      doThrow(new BBjAdminException("end failed")).when(admin).invalidateToken(TOKEN);

      BBjAdminFailure failure = assertThrows(BBjAdminFailure.class,
          () -> gateway.completeChallenge(CHALLENGE_TOKEN, CODE));

      assertEquals(UNAVAILABLE + "IllegalStateException: boom", failure.getMessage());
      verify(admin, times(1)).invalidateToken(TOKEN);
    }

    @Test
    void shouldNotEndAnyTokenWhenTheCodeIsRefused() throws Exception {
      completeFailingChallenge(createException(BBjAdminTwoFactorException.REASON_WRONG_CODE, null));

      verify(admin, never()).invalidateToken(anyString());
    }
  }

  @Nested
  class ResendCode {

    @Test
    void shouldAskToSendTheCodeAgain() {
      assertDoesNotThrow(() -> gateway.resendCode(CHALLENGE_TOKEN));

      factory.verify(() -> BBjAdminFactory.resendCode(loopback, 2002, false, 10000, CHALLENGE_TOKEN,
          null, null));
      factory.verifyNoMoreInteractions();
    }

    @ParameterizedTest
    @MethodSource("com.webforj.bbj.security.BBjAdminGatewayTwoFactorTest#getResendReasons")
    void shouldMapTheReasonOfTheResend(int reason, Kind kind) {
      BBjAdminFailure failure = resendFailingCode(createException(reason, null));

      assertEquals(kind, failure.getKind());
      assertNull(failure.getPendingChallenge());
    }

    @Test
    void shouldCarryTheReportedChallenge() {
      BBjAdminFailure failure =
          resendFailingCode(createException(BBjAdminTwoFactorException.REASON_CODE_REQUIRED,
              createChallenge(BBjAdminTwoFactorChallenge.METHOD_EMAIL)));

      assertEquals(Kind.TWO_FACTOR_REQUIRED, failure.getKind());
      assertEquals(NEXT_CHALLENGE_TOKEN, failure.getPendingChallenge().getToken());
    }

    @Test
    void shouldHideTheChallengeTokenAndTheTruststorePassword() {
      BBjSecurityConfigurationProperties properties =
          new BBjSecurityConfigurationProperties(ConfigFactory.empty());
      properties.setAdminSsl(true);
      properties.setAdminTruststore(TRUSTSTORE);
      properties.setAdminTruststorePassword(TRUSTSTORE_PASSWORD);
      BBjAdminGateway configured = new BBjAdminGateway(properties, clock);
      factory
          .when(() -> BBjAdminFactory.resendCode(loopback, 2002, true, 10000, CHALLENGE_TOKEN,
              TRUSTSTORE, TRUSTSTORE_PASSWORD))
          .thenThrow(new BBjAdminException(CHALLENGE_TOKEN + " " + TRUSTSTORE_PASSWORD));

      BBjAdminFailure failure =
          assertThrows(BBjAdminFailure.class, () -> configured.resendCode(CHALLENGE_TOKEN));

      assertEquals(UNAVAILABLE + "BBjAdminException: *** ***", failure.getMessage());
    }

    @Test
    void shouldGiveUnavailableForRuntimeFailure() {
      BBjAdminFailure failure = resendFailingCode(new IllegalStateException("boom"));

      assertEquals(Kind.UNAVAILABLE, failure.getKind());
      assertEquals(UNAVAILABLE + "IllegalStateException: boom", failure.getMessage());
    }
  }
}

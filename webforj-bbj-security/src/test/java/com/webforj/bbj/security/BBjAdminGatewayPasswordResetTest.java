package com.webforj.bbj.security;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.Mockito.mockStatic;

import com.basis.api.admin.BBjAdminException;
import com.basis.api.admin.BBjAdminFactory;
import com.basis.api.admin.BBjAdminTwoFactorException;
import com.typesafe.config.ConfigFactory;
import com.webforj.bbj.security.BBjAdminFailure.Kind;
import java.net.InetAddress;
import java.time.Clock;
import java.time.Instant;
import java.time.ZoneOffset;
import java.util.stream.Stream;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.MethodSource;
import org.junit.jupiter.params.provider.NullSource;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.MockedStatic;

class BBjAdminGatewayPasswordResetTest {
  private static final String REDIRECT_URL = "https://app.example.com/reset";
  private static final String TRUSTSTORE = "/etc/bbj/admin.p12";
  private static final String TRUSTSTORE_PASSWORD = "store-secret-2";
  private static final String UNAVAILABLE = "BBj Admin API is unavailable: ";
  private final Clock clock = Clock.fixed(Instant.parse("2026-01-01T00:00:00Z"), ZoneOffset.UTC);
  private MockedStatic<BBjAdminFactory> factory;
  private InetAddress loopback;
  private BBjAdminGateway gateway;

  @BeforeEach
  void setUp() throws Exception {
    factory = mockStatic(BBjAdminFactory.class);
    loopback = InetAddress.getByName("127.0.0.1");
    gateway =
        new BBjAdminGateway(new BBjSecurityConfigurationProperties(ConfigFactory.empty()), clock);
  }

  @AfterEach
  void tearDown() {
    factory.close();
  }

  private BBjAdminFailure requestFailingReset(Throwable failure) {
    factory.when(() -> BBjAdminFactory.requestPasswordReset(loopback, 2002, false, 10000, "alice",
        REDIRECT_URL, null, null)).thenThrow(failure);

    return assertThrows(BBjAdminFailure.class,
        () -> gateway.requestPasswordReset("alice", REDIRECT_URL));
  }

  private static Stream<Arguments> getReasons() {
    return Stream.of(
        Arguments.of(BBjAdminTwoFactorException.REASON_TOO_MANY_ATTEMPTS, Kind.THROTTLED),
        Arguments.of(BBjAdminTwoFactorException.REASON_INVALID_REQUEST, Kind.UNAVAILABLE),
        Arguments.of(BBjAdminTwoFactorException.REASON_EMAIL_FAILED, Kind.UNAVAILABLE));
  }

  @ParameterizedTest
  @NullSource
  @ValueSource(strings = REDIRECT_URL)
  void shouldHandTheRedirectUrlAsGiven(String redirectUrl) {
    assertDoesNotThrow(() -> gateway.requestPasswordReset("alice", redirectUrl));

    factory.verify(() -> BBjAdminFactory.requestPasswordReset(loopback, 2002, false, 10000, "alice",
        redirectUrl, null, null));
    factory.verifyNoMoreInteractions();
  }

  @ParameterizedTest
  @MethodSource("com.webforj.bbj.security.BBjAdminGatewayPasswordResetTest#getReasons")
  void shouldMapTheReasonOfTheRequest(int reason, Kind kind) {
    BBjAdminFailure failure =
        requestFailingReset(new BBjAdminTwoFactorException("refused", reason, null));

    assertEquals(kind, failure.getKind());
  }

  @Test
  void shouldGiveUnavailableForAdminFailure() {
    BBjAdminFailure failure = requestFailingReset(new BBjAdminException("boom"));

    assertEquals(Kind.UNAVAILABLE, failure.getKind());
    assertEquals(UNAVAILABLE + "BBjAdminException: boom", failure.getMessage());
  }

  @Test
  void shouldGiveUnavailableForRuntimeFailure() {
    BBjAdminFailure failure = requestFailingReset(new IllegalStateException("boom"));

    assertEquals(Kind.UNAVAILABLE, failure.getKind());
    assertEquals(UNAVAILABLE + "IllegalStateException: boom", failure.getMessage());
  }

  @Test
  void shouldHideTheTruststorePassword() {
    BBjSecurityConfigurationProperties properties =
        new BBjSecurityConfigurationProperties(ConfigFactory.empty());
    properties.setAdminSsl(true);
    properties.setAdminTruststore(TRUSTSTORE);
    properties.setAdminTruststorePassword(TRUSTSTORE_PASSWORD);
    BBjAdminGateway configured = new BBjAdminGateway(properties, clock);
    factory
        .when(() -> BBjAdminFactory.requestPasswordReset(loopback, 2002, true, 10000, "alice", null,
            TRUSTSTORE, TRUSTSTORE_PASSWORD))
        .thenThrow(new BBjAdminException("keystore " + TRUSTSTORE_PASSWORD + " refused"));

    BBjAdminFailure failure =
        assertThrows(BBjAdminFailure.class, () -> configured.requestPasswordReset("alice", null));

    assertEquals(UNAVAILABLE + "BBjAdminException: keystore *** refused", failure.getMessage());
  }
}

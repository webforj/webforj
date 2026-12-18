package com.webforj.bbj.security.model;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;

import java.time.Instant;
import org.junit.jupiter.api.Nested;
import org.junit.jupiter.api.Test;

class BBjTwoFactorChallengeTest {
  private static final Instant EXPIRES_AT = Instant.parse("2026-01-01T00:05:00Z");

  @Nested
  class Getters {

    @Test
    void shouldExposeTheGivenValues() {
      BBjTwoFactorChallenge challenge =
          new BBjTwoFactorChallenge(BBjTwoFactorMethod.EMAIL, EXPIRES_AT, 4);

      assertEquals(BBjTwoFactorMethod.EMAIL, challenge.getMethod());
      assertEquals(EXPIRES_AT, challenge.getExpiresAt());
      assertEquals(4, challenge.getAttemptsRemaining());
    }
  }

  @Nested
  class Description {

    @Test
    void shouldNameEveryValue() {
      BBjTwoFactorChallenge challenge =
          new BBjTwoFactorChallenge(BBjTwoFactorMethod.TOTP, EXPIRES_AT, 5);

      assertEquals("BBjTwoFactorChallenge [method=TOTP, expiresAt=2026-01-01T00:05:00Z, "
          + "attemptsRemaining=5]", challenge.toString());
    }
  }

  @Nested
  class Refusals {

    @Test
    void shouldRefuseNullMethod() {
      assertThrows(NullPointerException.class,
          () -> new BBjTwoFactorChallenge(null, EXPIRES_AT, 5));
    }

    @Test
    void shouldRefuseNullExpiry() {
      assertThrows(NullPointerException.class,
          () -> new BBjTwoFactorChallenge(BBjTwoFactorMethod.TOTP, null, 5));
    }
  }
}

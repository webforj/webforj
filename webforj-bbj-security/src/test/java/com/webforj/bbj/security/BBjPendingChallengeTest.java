package com.webforj.bbj.security;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;

import com.webforj.bbj.security.model.BBjTwoFactorChallenge;
import com.webforj.bbj.security.model.BBjTwoFactorMethod;
import java.time.Instant;
import org.junit.jupiter.api.Nested;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

class BBjPendingChallengeTest {
  private static final String TOKEN = "challenge-token-123";
  private final BBjTwoFactorChallenge challenge =
      new BBjTwoFactorChallenge(BBjTwoFactorMethod.TOTP, Instant.parse("2026-01-01T00:05:00Z"), 5);

  @Nested
  class Getters {

    @Test
    void shouldExposeTheGivenValues() {
      BBjPendingChallenge pending = new BBjPendingChallenge(TOKEN, challenge);

      assertEquals(TOKEN, pending.getToken());
      assertSame(challenge, pending.getChallenge());
    }
  }

  @Nested
  class Description {

    @Test
    void shouldKeepTheTokenOutOfTheDescription() {
      BBjPendingChallenge pending = new BBjPendingChallenge(TOKEN, challenge);

      assertEquals("BBjPendingChallenge [challenge=" + challenge + "]", pending.toString());
      assertFalse(pending.toString().contains(TOKEN));
    }
  }

  @Nested
  class Refusals {

    @Test
    void shouldRefuseNullToken() {
      assertThrows(NullPointerException.class, () -> new BBjPendingChallenge(null, challenge));
    }

    @Test
    void shouldRefuseNullChallenge() {
      assertThrows(NullPointerException.class, () -> new BBjPendingChallenge(TOKEN, null));
    }

    @ParameterizedTest
    @ValueSource(strings = {"", "  ", "\t"})
    void shouldRefuseBlankToken(String token) {
      assertThrows(IllegalArgumentException.class, () -> new BBjPendingChallenge(token, challenge));
    }
  }
}

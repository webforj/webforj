package com.webforj.bbj.security;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;

import com.webforj.bbj.security.BBjAdminFailure.Kind;
import com.webforj.bbj.security.model.BBjTwoFactorChallenge;
import com.webforj.bbj.security.model.BBjTwoFactorMethod;
import java.time.Instant;
import org.junit.jupiter.api.Test;

class BBjAdminFailureTest {

  @Test
  void shouldCarryNoChallengeForKindAndMessage() {
    BBjAdminFailure failure = new BBjAdminFailure(Kind.TWO_FACTOR_REQUIRED, "code required");

    assertEquals(Kind.TWO_FACTOR_REQUIRED, failure.getKind());
    assertEquals("code required", failure.getMessage());
    assertNull(failure.getPendingChallenge());
  }

  @Test
  void shouldCarryTheChallengeAsTwoFactorRequired() {
    BBjPendingChallenge pending = new BBjPendingChallenge("challenge-token-123",
        new BBjTwoFactorChallenge(BBjTwoFactorMethod.EMAIL, Instant.EPOCH, 5));

    BBjAdminFailure failure = new BBjAdminFailure(pending, "code required");

    assertEquals(Kind.TWO_FACTOR_REQUIRED, failure.getKind());
    assertEquals("code required", failure.getMessage());
    assertSame(pending, failure.getPendingChallenge());
  }

  @Test
  void shouldRefuseNullChallenge() {
    BBjPendingChallenge pending = null;

    assertThrows(NullPointerException.class, () -> new BBjAdminFailure(pending, "code required"));
  }
}

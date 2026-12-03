package com.webforj.bbj.security.model;

import java.time.Instant;
import java.util.Objects;

/**
 * A sign in that waits for its 2-factor code.
 *
 * @author Christian Liebhardt
 * @since 26.03
 */
public class BBjTwoFactorChallenge {
  private final BBjTwoFactorMethod method;
  private final Instant expiresAt;
  private final int attemptsRemaining;

  /**
   * Creates a challenge.
   *
   * @param method the way the user receives the code
   * @param expiresAt the moment the challenge expires
   * @param attemptsRemaining the number of codes BBj still accepts for the challenge
   *
   * @throws NullPointerException if {@code method} or {@code expiresAt} is {@code null}
   */
  public BBjTwoFactorChallenge(BBjTwoFactorMethod method, Instant expiresAt,
      int attemptsRemaining) {
    this.method = Objects.requireNonNull(method, "method");
    this.expiresAt = Objects.requireNonNull(expiresAt, "expiresAt");
    this.attemptsRemaining = attemptsRemaining;
  }

  /**
   * Gets the way the user receives the code.
   *
   * @return the method
   */
  public BBjTwoFactorMethod getMethod() {
    return method;
  }

  /**
   * Gets the moment the challenge expires.
   *
   * @return the expiry
   */
  public Instant getExpiresAt() {
    return expiresAt;
  }

  /**
   * Gets the number of codes BBj still accepts for the challenge.
   *
   * @return the remaining attempts
   */
  public int getAttemptsRemaining() {
    return attemptsRemaining;
  }

  /**
   * Gets a text form of the challenge.
   *
   * @return the text form
   */
  @Override
  public String toString() {
    return "BBjTwoFactorChallenge [method=" + method + ", expiresAt=" + expiresAt
        + ", attemptsRemaining=" + attemptsRemaining + "]";
  }
}

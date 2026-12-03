package com.webforj.bbj.security;

import com.webforj.bbj.security.model.BBjTwoFactorChallenge;
import java.util.Objects;

/**
 * A {@link BBjTwoFactorChallenge} together with the token that the code step sends to BBj.
 *
 * @author Christian Liebhardt
 * @since 26.03
 */
final class BBjPendingChallenge {
  private final String token;
  private final BBjTwoFactorChallenge challenge;

  /**
   * Creates a pending challenge.
   *
   * @param token the token of the challenge
   * @param challenge the data of the challenge
   *
   * @throws NullPointerException if any parameter is {@code null}
   * @throws IllegalArgumentException if {@code token} is blank
   */
  BBjPendingChallenge(String token, BBjTwoFactorChallenge challenge) {
    Objects.requireNonNull(token, "token");
    Objects.requireNonNull(challenge, "challenge");
    if (token.isBlank()) {
      throw new IllegalArgumentException("token cannot be empty");
    }
    this.token = token;
    this.challenge = challenge;
  }

  /**
   * Gets a text form of the pending challenge that leaves out the token.
   *
   * @return the text form
   */
  @Override
  public String toString() {
    return "BBjPendingChallenge [challenge=" + challenge + "]";
  }

  String getToken() {
    return token;
  }

  BBjTwoFactorChallenge getChallenge() {
    return challenge;
  }
}

package com.webforj.bbj.security;

import java.util.Objects;

/**
 * Signals that a call to the BBj Admin API did not succeed.
 *
 * <p>
 * The kind of the failure tells the cause.
 * </p>
 *
 * @author Christian Liebhardt
 * @since 26.03
 */
public final class BBjAdminFailure extends RuntimeException {
  private final Kind kind;
  private final transient BBjPendingChallenge pendingChallenge;

  /**
   * Creates a failure.
   *
   * @param kind the kind of the failure
   * @param message the message of the failure
   */
  public BBjAdminFailure(Kind kind, String message) {
    super(message);
    this.kind = kind;
    pendingChallenge = null;
  }

  /**
   * Creates a failure of the kind {@link Kind#TWO_FACTOR_REQUIRED} that carries the challenge the
   * code step completes.
   *
   * @param pendingChallenge the challenge that waits for its code
   * @param message the message of the failure
   *
   * @throws NullPointerException if {@code pendingChallenge} is {@code null}
   */
  BBjAdminFailure(BBjPendingChallenge pendingChallenge, String message) {
    super(message);
    kind = Kind.TWO_FACTOR_REQUIRED;
    this.pendingChallenge = Objects.requireNonNull(pendingChallenge, "pendingChallenge");
  }

  /**
   * Gets the kind of the failure.
   *
   * @return the kind
   */
  public Kind getKind() {
    return kind;
  }

  BBjPendingChallenge getPendingChallenge() {
    return pendingChallenge;
  }

  /**
   * The cause of a failure.
   *
   * @since 26.03
   */
  public enum Kind {
    /** The user name or the password was refused. */
    INVALID_CREDENTIALS,

    /** The account needs a 2 factor code that was not given or was refused. */
    TWO_FACTOR_REQUIRED,

    /** The 2 factor challenge expired, ran out of attempts or is not known to the server. */
    CHALLENGE_EXPIRED,

    /** The server blocks 2 factor code checks for the user for a while. */
    THROTTLED,

    /** The server refused an issued token as expired, unverifiable or from a failed login. */
    TOKEN_REJECTED,

    /** The Admin API could not be reached or could not complete the call. */
    UNAVAILABLE
  }
}

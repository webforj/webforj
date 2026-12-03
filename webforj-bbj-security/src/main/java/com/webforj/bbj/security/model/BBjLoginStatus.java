package com.webforj.bbj.security.model;

/**
 * The outcome of a sign in.
 *
 * @author Christian Liebhardt
 * @since 26.03
 */
public enum BBjLoginStatus {
  /** The user signed in. */
  AUTHENTICATED,

  /** The credentials were refused or are not acceptable. */
  INVALID_CREDENTIALS,

  /** The sign in could not be completed, for example because BBj cannot be reached. */
  UNAVAILABLE,

  /** The account needs a 2 factor code and no accepted code was given. */
  TWO_FACTOR_REQUIRED,

  /** The code step cannot go on. The user signs in again with the password. */
  CODE_EXPIRED,

  /** BBj blocks 2 factor code checks for the user for a while. The user tries again later. */
  THROTTLED
}

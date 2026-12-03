package com.webforj.bbj.security.model;

/**
 * The way a user receives the 2 factor code.
 *
 * @author Christian Liebhardt
 * @since 26.03
 */
public enum BBjTwoFactorMethod {
  /** The code comes from an authenticator app. */
  TOTP,

  /** The code is sent by email. */
  EMAIL
}

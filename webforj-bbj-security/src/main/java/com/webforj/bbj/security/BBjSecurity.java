package com.webforj.bbj.security;

import com.webforj.bbj.security.model.BBjLoginStatus;
import com.webforj.bbj.security.model.BBjPermissions;
import com.webforj.bbj.security.model.BBjPrincipal;
import com.webforj.bbj.security.model.BBjTwoFactorChallenge;
import com.webforj.component.login.Login;
import com.webforj.component.login.event.LoginSubmitEvent;
import com.webforj.environment.ObjectTable;
import java.util.Objects;
import java.util.Optional;
import java.util.Set;
import java.util.function.Function;
import java.util.function.Predicate;
import java.util.function.Supplier;

/**
 * Entry point of an app to sign users in and out against BBj and to read the user that signed in.
 *
 * <p>
 * The calls work on the {@link BBjAuthenticationService} of the current environment. When BBj
 * security is not set up for the app, {@code login} reports {@link BBjLoginStatus#UNAVAILABLE},
 * {@code logout} does nothing and {@code currentUser} is empty.
 * </p>
 *
 * @author Christian Liebhardt
 * @since 26.03
 */
public final class BBjSecurity {
  /**
   * The key under which the {@link BBjAuthenticationService} is stored in the object table.
   */
  public static final String SERVICE_KEY = BBjAuthenticationService.class.getName();
  private static final String USER_NAME = "userName";

  private BBjSecurity() {}

  /**
   * Signs a user in.
   *
   * <p>
   * The sign in runs on the calling thread. After a successful sign in the app navigates to the
   * location the user requested before signing in, or to the default success path. When this method
   * returns, the navigation has happened.
   * </p>
   *
   * <p>
   * When the account needs a 2-factor code, the sign in ends as
   * {@link BBjLoginStatus#TWO_FACTOR_REQUIRED} and the 2 factor challenge BBj issued is kept. The
   * password is not kept. {@link #submitCode(String)} completes the challenge and
   * {@link #cancelLogin()} ends it. When {@code two-factor.code-path} is configured, the app also
   * navigates to that path.
   * </p>
   *
   * @param userName the username
   * @param password the password
   *
   * @return the status of the sign in
   * @throws NullPointerException if any parameter is {@code null}
   */
  public static BBjLoginStatus login(String userName, String password) {
    Objects.requireNonNull(userName, USER_NAME);
    Objects.requireNonNull(password, "password");

    return openLocationOfStatus(sendLogin(userName, password));
  }

  /**
   * Signs a user in and asks for a 2 factor code when the account needs one.
   *
   * <p>
   * The sign in runs on the calling thread. It sends the password once. While BBj asks for a 2-
   * factor code or refuses the given one, the code provider is asked for a code and the code is
   * sent to complete the 2 factor challenge. The provider receives {@code false} on the first ask
   * and {@code true} on each ask after a refused code. When the provider returns {@code null} or a
   * blank code, the sign in stops and ends as {@link BBjLoginStatus#TWO_FACTOR_REQUIRED}. When BBj
   * ends the challenge, the sign in ends as {@link BBjLoginStatus#CODE_EXPIRED}. After a successful
   * sign in the app navigates to the location the user requested before signing in, or to the
   * default success path. When this method returns, the navigation has happened. No 2 factor
   * challenge is kept.
   * </p>
   *
   * @param userName the username
   * @param password the password
   * @param codeProvider gives the 2-factor code, or {@code null} or a blank code to stop the sign
   *        in
   *
   * @return the status of the sign in
   * @throws NullPointerException if any parameter is {@code null}
   */
  public static BBjLoginStatus login(String userName, String password,
      Function<Boolean, String> codeProvider) {
    Objects.requireNonNull(userName, USER_NAME);
    Objects.requireNonNull(password, "password");
    Objects.requireNonNull(codeProvider, "codeProvider");

    return openTargetLocationOnSuccess(getStatus(userName, password, codeProvider));
  }

  /**
   * Signs in the user whose credentials a {@link Login} component submitted.
   *
   * <p>
   * The component shows no error while the sign in runs. When the credentials are invalid the
   * component shows its error state. When the sign in is unavailable or BBj blocks code checks for
   * the user, the component shows no error and is enabled again. When the account needs a 2 factor
   * code, the sign in ends as {@link BBjLoginStatus#TWO_FACTOR_REQUIRED} with no error, and the 2
   * factor challenge BBj issued is kept. The password is not kept. {@link #submitCode(String)}
   * completes the challenge and {@link #cancelLogin()} ends it. When {@code two-factor.code-path}
   * is configured, the app navigates to that path and the component is closed. After a successful
   * sign in the component is closed and then the app navigates to the location the user requested
   * before signing in, or to the default success path. Otherwise the component is enabled again.
   * </p>
   *
   * @param event the submit event of the component
   *
   * @return the status of the sign in
   * @throws NullPointerException if {@code event} is {@code null}
   * @throws ClassCastException if the source of the event is not a {@link Login}
   */
  public static BBjLoginStatus login(LoginSubmitEvent event) {
    return handleSubmit(event, () -> sendLogin(event.getUsername(), event.getPassword()),
        BBjSecurity::isCodeLocationOpened);
  }

  /**
   * Signs in the user whose credentials a {@link Login} component submitted and asks for a 2 factor
   * code when the account needs one.
   *
   * <p>
   * The component shows no error while the sign in runs. The sign in sends the password once. While
   * BBj asks for a 2 factor code or refuses the given one, the code provider is asked for a code
   * and the code is sent to complete the 2 factor challenge. The provider receives {@code false} on
   * the first ask and {@code true} on each ask after a refused code. When the provider returns
   * {@code null} or a blank code, the sign in stops and ends as
   * {@link BBjLoginStatus#TWO_FACTOR_REQUIRED} with no error. When BBj ends the challenge, the sign
   * in ends as {@link BBjLoginStatus#CODE_EXPIRED}. No 2 factor challenge is kept.
   * </p>
   *
   * <p>
   * When the credentials are invalid the component shows its error state. When the sign in is
   * unavailable or BBj blocks code checks for the user, the component shows no error. After a
   * successful sign in the component is closed and then the app navigates to the location the user
   * requested before signing in, or to the default success path. Otherwise the component is enabled
   * again, also when the sign in or the code provider throws.
   * </p>
   *
   * @param event the submit event of the component
   * @param codeProvider gives the 2 factor code, or {@code null} or a blank code to stop the sign
   *        in
   *
   * @return the status of the sign in
   * @throws NullPointerException if any parameter is {@code null}
   * @throws ClassCastException if the source of the event is not a {@link Login}
   */
  public static BBjLoginStatus login(LoginSubmitEvent event,
      Function<Boolean, String> codeProvider) {
    Objects.requireNonNull(event, "event");
    Objects.requireNonNull(codeProvider, "codeProvider");

    return handleSubmit(event,
        () -> getStatus(event.getUsername(), event.getPassword(), codeProvider), status -> false);
  }

  /**
   * Completes a sign in that waits for its 2 factor code.
   *
   * <p>
   * The sign in was started by {@link #login(String, String)} or {@link #login(LoginSubmitEvent)}
   * and ended as {@link BBjLoginStatus#TWO_FACTOR_REQUIRED}. The code is sent to complete the kept
   * 2 factor challenge. When BBj refuses the code and keeps the challenge, the status is
   * {@link BBjLoginStatus#TWO_FACTOR_REQUIRED} and the challenge stays for another code. After a
   * successful sign in the app navigates to the location the user requested before signing in, or
   * to the default success path. When this method returns, the navigation has happened.
   * </p>
   *
   * <p>
   * When no challenge is kept, or BBj ended it because it expired or ran out of attempts, the
   * status is {@link BBjLoginStatus#CODE_EXPIRED} and the user signs in again with the password.
   * When BBj blocks code checks for the user, the status is {@link BBjLoginStatus#THROTTLED}. A
   * reload of the page keeps the challenge when the session store is available. Any status other
   * than {@link BBjLoginStatus#TWO_FACTOR_REQUIRED} ends the challenge. When BBj security is not
   * set up for the app, the status is {@link BBjLoginStatus#UNAVAILABLE}.
   * </p>
   *
   * @param code the 2 factor code
   *
   * @return the status of the code step
   * @throws NullPointerException if {@code code} is {@code null}
   */
  public static BBjLoginStatus submitCode(String code) {
    Objects.requireNonNull(code, "code");

    return openTargetLocationOnSuccess(sendCode(code));
  }

  /**
   * Ends a sign in that waits for its 2 factor code.
   *
   * <p>
   * The kept 2 factor challenge is forgotten. When no challenge is kept, or BBj security is not set
   * up for the app, nothing happens.
   * </p>
   */
  public static void cancelLogin() {
    getService().ifPresent(BBjAuthenticationService::clearPending);
  }

  /**
   * Gets the 2 factor challenge of the sign in that waits for its code.
   *
   * <p>
   * The challenge tells how the user receives the code, when it expires and how many codes BBj
   * still accepts. A reload of the page keeps the challenge when the session store is available.
   * </p>
   *
   * @return the challenge, or empty if no sign in waits for its code or BBj security is not set up
   */
  public static Optional<BBjTwoFactorChallenge> getPendingChallenge() {
    return getService().flatMap(BBjAuthenticationService::getPendingChallenge);
  }

  /**
   * Asks BBj to send the email code of a sign in that waits for its 2 factor code again.
   *
   * <p>
   * When BBj sent the code, the status is {@link BBjLoginStatus#TWO_FACTOR_REQUIRED} and the
   * challenge stays. When no challenge is kept, or BBj ended it, the status is
   * {@link BBjLoginStatus#CODE_EXPIRED} and the user signs in again with the password. When BBj
   * blocks the request for the user, the status is {@link BBjLoginStatus#THROTTLED} and the
   * challenge stays. When BBj cannot be reached, the status is {@link BBjLoginStatus#UNAVAILABLE}
   * and the challenge stays. No location is opened. When BBj security is not set up for the app,
   * the status is {@link BBjLoginStatus#UNAVAILABLE}.
   * </p>
   *
   * @return the status of the code step
   */
  public static BBjLoginStatus resendCode() {
    return getService().map(BBjAuthenticationService::resendCode)
        .orElse(BBjLoginStatus.UNAVAILABLE);
  }

  /**
   * Asks BBj to send a password reset email to a user.
   *
   * <p>
   * The configured {@code password-reset.redirect-url} is handed to BBj. The sign in and a sign in
   * that waits for its 2 factor code stay as they are. BBj accepts the request for unknown users as
   * well, so the result never tells whether the user exists.
   * </p>
   *
   * @param userName the user name
   *
   * @return {@code true} if BBj accepted the request, {@code false} if the request failed or BBj
   *         security is not set up
   * @throws NullPointerException if {@code userName} is {@code null}
   */
  public static boolean requestPasswordReset(String userName) {
    Objects.requireNonNull(userName, USER_NAME);

    return getService().map(it -> it.requestPasswordReset(userName)).orElse(false);
  }

  /**
   * Signs the current user out.
   *
   * <p>
   * When nobody has signed in, nothing happens. Otherwise the user is signed out at once, the
   * requested location is forgotten and the app opens the logout location. Then the login token is
   * ended. A failure to end it is logged and the token expires on its own. When BBj security is not
   * set up for the app, nothing happens.
   * </p>
   */
  public static void logout() {
    getService().ifPresent(BBjAuthenticationService::logout);
  }

  /**
   * Checks whether the user that signed in holds a role.
   *
   * <p>
   * The roles of a user are the names of the BBj security groups the user is a member of. The name
   * is compared exactly, case sensitive.
   * </p>
   *
   * <p>
   * The sign in is checked first. A sign in that expired, that was removed from the session store
   * or that the server no longer accepts reads as nobody signed in.
   * </p>
   *
   * @param role the name of the role
   *
   * @return {@code true} if the signed-in user holds the role, {@code false} if nobody has signed
   *         in, BBj security is not set up, or the role is {@code null}
   */
  public static boolean hasRole(String role) {
    return role != null && currentUser().map(BBjPrincipal::getRoles)
        .filter(createContainsPredicate(role)).isPresent();
  }

  /**
   * Checks whether the user that signed in holds an authority.
   *
   * <p>
   * The authorities of a user are the names of the {@link BBjPermissions} the user holds. The name
   * is compared exactly, case sensitive.
   * </p>
   *
   * <p>
   * The sign in is checked first. A sign in that expired, that was removed from the session store
   * or that the server no longer accepts reads as nobody signed in.
   * </p>
   *
   * @param authority the name of the authority
   *
   * @return {@code true} if the signed-in user holds the authority, {@code false} if nobody has
   *         signed in, BBj security is not set up, or the authority is {@code null}
   */
  public static boolean hasAuthority(String authority) {
    return authority != null && currentUser().map(BBjPrincipal::getAuthorities)
        .filter(createContainsPredicate(authority)).isPresent();
  }

  /**
   * Checks whether the user that signed in holds a {@link BBjPermissions} permission.
   *
   * <p>
   * The sign in is checked first. A sign in that expired, that was removed from the session store
   * or that the server no longer accepts reads as nobody signed in.
   * </p>
   *
   * @param permission the permission
   *
   * @return {@code true} if the signed in user holds the permission, {@code false} if nobody has
   *         signed in, BBj security is not set up, or the permission is {@code null}
   */
  public static boolean hasAuthority(BBjPermissions permission) {
    return permission != null && hasAuthority(permission.toString());
  }

  /**
   * Gets the user that signed in.
   *
   * <p>
   * The sign in is checked first. A sign in that expired, that was removed from the session store
   * or that the server no longer accepts reads as nobody signed in.
   * </p>
   *
   * @return the signed-in user, or empty if nobody has signed in or BBj security is not set up
   */
  public static Optional<BBjPrincipal> currentUser() {
    return getService().flatMap(BBjAuthenticationService::currentUser);
  }

  private static Predicate<Set<String>> createContainsPredicate(String value) {
    return set -> set.contains(value);
  }

  private static BBjLoginStatus handleSubmit(LoginSubmitEvent event,
      Supplier<BBjLoginStatus> signIn, Predicate<BBjLoginStatus> isRedirected) {
    Objects.requireNonNull(event, "event");

    Login login = (Login) event.getComponent();
    login.setError(false);
    BBjLoginStatus status;
    try {
      status = signIn.get();
    } catch (RuntimeException e) {
      login.setEnabled(true);
      throw e;
    }

    if (status == BBjLoginStatus.INVALID_CREDENTIALS) {
      login.setError(true);
    }

    if (status == BBjLoginStatus.AUTHENTICATED) {
      login.close();
      getService().ifPresent(BBjAuthenticationService::openTargetLocation);
    } else if (isRedirected.test(status)) {
      login.close();
      getService().ifPresent(BBjAuthenticationService::openCodeLocation);
    } else {
      login.setEnabled(true);
    }

    return status;
  }

  private static BBjLoginStatus openTargetLocationOnSuccess(BBjLoginStatus status) {
    if (status == BBjLoginStatus.AUTHENTICATED) {
      getService().ifPresent(BBjAuthenticationService::openTargetLocation);
    }

    return status;
  }

  private static BBjLoginStatus openLocationOfStatus(BBjLoginStatus status) {
    if (status == BBjLoginStatus.TWO_FACTOR_REQUIRED) {
      getService().ifPresent(BBjAuthenticationService::openCodeLocation);
    }

    return openTargetLocationOnSuccess(status);
  }

  private static boolean isCodeLocationOpened(BBjLoginStatus status) {
    return status == BBjLoginStatus.TWO_FACTOR_REQUIRED
        && getService().map(BBjAuthenticationService::hasCodeLocation).orElse(false);
  }

  private static BBjLoginStatus getStatus(String userName, String password,
      Function<Boolean, String> codeProvider) {
    try {
      var status = sendLogin(userName, password);
      var retry = false;
      while (status == BBjLoginStatus.TWO_FACTOR_REQUIRED) {
        var code = codeProvider.apply(retry);
        if (code == null || code.isBlank()) {
          return status;
        }

        retry = true;
        status = sendCode(code);
      }

      return status;
    } finally {
      cancelLogin();
    }
  }

  private static BBjLoginStatus sendLogin(String userName, String password) {
    return getService().map(it -> it.login(userName, password)).orElse(BBjLoginStatus.UNAVAILABLE);
  }

  private static BBjLoginStatus sendCode(String code) {
    return getService().map(it -> it.sendCode(code)).orElse(BBjLoginStatus.UNAVAILABLE);
  }

  private static Optional<BBjAuthenticationService> getService() {
    if (ObjectTable.contains(SERVICE_KEY)) {
      return Optional.of((BBjAuthenticationService) ObjectTable.get(SERVICE_KEY));
    }

    return Optional.empty();
  }
}

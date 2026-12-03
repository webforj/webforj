package com.webforj.bbj.security;

import static com.basis.api.admin.BBjAdminTwoFactorException.REASON_CODE_REQUIRED;
import static com.basis.api.admin.BBjAdminTwoFactorException.REASON_EMAIL_FAILED;
import static com.basis.api.admin.BBjAdminTwoFactorException.REASON_INVALID_REQUEST;
import static com.basis.api.admin.BBjAdminTwoFactorException.REASON_SIGN_IN_AGAIN;
import static com.basis.api.admin.BBjAdminTwoFactorException.REASON_TOO_MANY_ATTEMPTS;
import static com.basis.api.admin.BBjAdminTwoFactorException.REASON_WRONG_CODE;

import com.basis.api.admin.BBjAdminBase;
import com.basis.api.admin.BBjAdminException;
import com.basis.api.admin.BBjAdminFactory;
import com.basis.api.admin.BBjAdminTwoFactorChallenge;
import com.basis.api.admin.BBjAdminTwoFactorException;
import com.webforj.bbj.security.model.BBjPermissions;
import com.webforj.bbj.security.model.BBjPrincipal;
import com.webforj.bbj.security.model.BBjSession;
import com.webforj.bbj.security.model.BBjTwoFactorChallenge;
import com.webforj.bbj.security.model.BBjTwoFactorMethod;
import java.lang.System.Logger;
import java.lang.System.Logger.Level;
import java.net.InetAddress;
import java.net.UnknownHostException;
import java.time.Clock;
import java.time.Duration;
import java.time.Instant;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.Comparator;
import java.util.HashSet;
import java.util.IdentityHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.Set;
import java.util.regex.Pattern;

/**
 * Opens sessions for users through the BBj Admin API.
 *
 * <p>
 * The host, the port, the use of SSL, the truststore, the time limit and the lifetime of the token
 * come from the {@link BBjSecurityConfigurationProperties} that were given when the gateway was
 * created. A failure never carries the password, the 2-factor code, the token of a 2 factor
 * challenge, the truststore password or the token in its message.
 * </p>
 *
 * @author Christian Liebhardt
 * @since 26.03
 */
public final class BBjAdminGateway {
  private static final Logger logger = System.getLogger(BBjAdminGateway.class.getName());
  private static final String MASK = "***";
  private static final String REFUSED_LOGIN_PREFIX = "server failed login:";
  private static final String ENTRY_SEPARATOR = " / ";
  private static final int MAX_CAUSES = 5;
  private static final int MAX_DETAIL_LENGTH = 300;
  private static final char FIRST_PRINTABLE = ' ';
  private static final char DELETE = '\u007f';
  private static final Pattern TOKEN_SHAPE =
      Pattern.compile("eyJ[A-Za-z0-9_-]*\\.[A-Za-z0-9_-]+\\.[A-Za-z0-9_-]+");
  private final String host;
  private final int port;
  private final boolean ssl;
  private final String truststore;
  private final String truststorePassword;
  private final int timeoutMillis;
  private final Duration tokenLifetime;
  private final Clock clock;

  /**
   * Creates a gateway that measures token lifetimes with the system clock.
   *
   * @param properties the configuration of the Admin API connection
   *
   * @throws NullPointerException if {@code properties} is {@code null}
   */
  BBjAdminGateway(BBjSecurityConfigurationProperties properties) {
    this(properties, Clock.systemUTC());
  }

  /**
   * Creates a gateway that measures token lifetimes with the given clock.
   *
   * @param properties the configuration of the Admin API connection
   * @param clock the clock that gives the start of a session
   *
   * @throws NullPointerException if any parameter is {@code null}
   */
  BBjAdminGateway(BBjSecurityConfigurationProperties properties, Clock clock) {
    Objects.requireNonNull(properties, "properties");
    this.clock = Objects.requireNonNull(clock, "clock");
    host = properties.getAdminHost();
    port = properties.getAdminPort();
    ssl = properties.getAdminSsl();
    truststore = properties.getAdminTruststore();
    truststorePassword = properties.getAdminTruststorePassword();
    timeoutMillis = (int) Duration.ofSeconds(properties.getAdminTimeoutSeconds()).toMillis();
    tokenLifetime = Duration.ofMinutes(properties.getTokenMinutes());
  }

  /**
   * Signs a user in and opens a session for them.
   *
   * <p>
   * The call blocks until the Admin API answers or the time limit passes. The principal of the
   * session carries the username the Admin API reports, the names of the BBj security groups of the
   * user as roles, and the names of the {@link BBjPermissions} the user holds as authorities. The
   * session expires after the configured token lifetime, counted from the start of the call. When
   * the username, the group names or the permissions cannot be read after the token was issued, the
   * token is ended.
   * </p>
   *
   * @param userName the username
   * @param password the password
   *
   * @return the opened session
   * @throws NullPointerException if {@code userName} or {@code password} is {@code null}
   * @throws BBjAdminFailure with the kind {@code INVALID_CREDENTIALS} when the username or the
   *         password is refused, {@code TWO_FACTOR_REQUIRED} when the account needs a 2-factor
   *         code, with the challenge BBj opened when BBj reports one, {@code THROTTLED} when BBj
   *         blocks the sign in for a while, {@code TOKEN_REJECTED} when the server refuses the
   *         issued token, and {@code UNAVAILABLE} when the Admin API cannot be reached or fails
   *         otherwise
   */
  BBjSession openSession(String userName, String password) {
    Objects.requireNonNull(userName, "userName");
    Objects.requireNonNull(password, "password");
    Instant start = clock.instant();
    String token = fetchToken(userName, password);

    return createSession(token, start, password);
  }

  /**
   * Completes a 2 factor challenge with a code and opens a session for its user.
   *
   * <p>
   * The call blocks until the Admin API answers or the time limit passes. The session carries the
   * same principal as a session of {@link #openSession(String, String)} and expires after the
   * configured token lifetime, counted from the start of the call. When the principal cannot be
   * read after the token was issued, the token is ended.
   * </p>
   *
   * @param challengeToken the token of the challenge
   * @param code the 2-factor code
   *
   * @return the opened session
   * @throws NullPointerException if any parameter is {@code null}
   * @throws BBjAdminFailure with the kind {@code TWO_FACTOR_REQUIRED} when BBj refuses the code,
   *         with the challenge BBj keeps when BBj reports one, {@code CHALLENGE_EXPIRED} when the
   *         challenge expired, ran out of attempts or is not known, {@code THROTTLED} when BBj
   *         blocks code checks for the user for a while, {@code TOKEN_REJECTED} when the server
   *         refuses the issued token, and {@code UNAVAILABLE} when the Admin API cannot be reached
   *         or fails otherwise
   */
  BBjSession completeChallenge(String challengeToken, String code) {
    Objects.requireNonNull(challengeToken, "challengeToken");
    Objects.requireNonNull(code, "code");
    Instant start = clock.instant();
    String token = fetchCodeToken(challengeToken, code);

    return createSession(token, start, challengeToken, code);
  }

  /**
   * Asks BBj to send the email code of a 2 factor challenge again.
   *
   * <p>
   * The call blocks until the Admin API answers or the time limit passes.
   * </p>
   *
   * @param challengeToken the token of the challenge
   *
   * @throws NullPointerException if {@code challengeToken} is {@code null}
   * @throws BBjAdminFailure with the kind {@code CHALLENGE_EXPIRED} when the challenge expired, ran
   *         out of attempts or is not known, {@code THROTTLED} when BBj sends no further code for
   *         now, {@code TWO_FACTOR_REQUIRED} when BBj reports the challenge again, and
   *         {@code UNAVAILABLE} when the challenge has no email code, the email cannot be sent, or
   *         the Admin API cannot be reached or fails otherwise
   */
  void resendCode(String challengeToken) {
    Objects.requireNonNull(challengeToken, "challengeToken");
    try {
      BBjAdminFactory.resendCode(getAddress(), port, ssl, timeoutMillis, challengeToken, truststore,
          truststorePassword);
    } catch (BBjAdminException | UnknownHostException | RuntimeException e) {
      throw toFailure(CallKind.SIGN_IN, e, challengeToken);
    }
  }

  /**
   * Asks BBj to send a password reset email to a user.
   *
   * <p>
   * The call blocks until the Admin API answers or the time limit passes. The redirect URL is
   * handed to BBj as given. BBj accepts the request for unknown users and for users without an
   * email address as well, and sends the email after it accepted the request.
   * </p>
   *
   * @param userName the username
   * @param redirectUrl the redirect URL of the password reset, or {@code null} for none
   *
   * @throws NullPointerException if {@code userName} is {@code null}
   * @throws BBjAdminFailure when BBj refuses the request, for example because password reset is
   *         turned off, the redirect URL is not allowed or BBj takes no further requests for now,
   *         and when the Admin API cannot be reached or fails otherwise
   */
  void requestPasswordReset(String userName, String redirectUrl) {
    Objects.requireNonNull(userName, "userName");
    try {
      BBjAdminFactory.requestPasswordReset(getAddress(), port, ssl, timeoutMillis, userName,
          redirectUrl, truststore, truststorePassword);
    } catch (BBjAdminException | UnknownHostException | RuntimeException e) {
      throw toFailure(CallKind.SIGN_IN, e);
    }
  }

  /**
   * Ends the login token of a session.
   *
   * <p>
   * The call blocks until the Admin API answers or the time limit passes. Nothing happens when the
   * session is {@code null}.
   * </p>
   *
   * @param session the session whose token is ended
   *
   * @throws BBjAdminFailure with the kind {@code TOKEN_REJECTED} when the server refuses the token,
   *         for example because it ended already, and {@code UNAVAILABLE} when the Admin API cannot
   *         be reached or fails otherwise
   */
  void closeSession(BBjSession session) {
    if (session == null) {
      return;
    }
    var token = session.getToken();
    try {
      sendCall(token, admin -> {
        admin.invalidateToken(token);
        return null;
      });
    } catch (BBjAdminException | UnknownHostException | RuntimeException e) {
      throw toFailure(CallKind.TOKEN, e, token);
    }
  }

  String readUserName(BBjSession session) {
    if (session == null) {
      return null;
    }
    var token = session.getToken();
    try {
      return sendCall(token, BBjAdminBase::getUser);
    } catch (BBjAdminException | UnknownHostException | RuntimeException e) {
      throw toFailure(CallKind.TOKEN, e, token);
    }
  }

  BBjSession renewSession(BBjSession session) {
    if (session == null) {
      return null;
    }
    var oldToken = session.getToken();
    String newToken = null;
    try {
      var minutes = tokenLifetime.getSeconds() / 60;
      newToken = sendCall(oldToken, admin -> admin.renewToken(minutes, false));
      var expiry = clock.instant().plus(tokenLifetime);
      var token = newToken;
      var principal = sendCall(newToken, admin -> readPrincipal(admin, token));

      return new BBjSession(principal, newToken, expiry);
    } catch (Exception e) {
      BBjAdminFailure failure = toFailure(CallKind.TOKEN, e, oldToken, newToken);
      if (newToken != null) {
        endQuietly(newToken);
      }

      throw failure;
    }
  }

  private InetAddress getAddress() throws UnknownHostException {
    return InetAddress.getByName(host);
  }

  private String fetchToken(String userName, String password) {
    try {
      return BBjAdminFactory.getAuthToken(getAddress(), port, ssl, timeoutMillis, userName,
          password, Locale.ENGLISH, truststore, truststorePassword, tokenLifetime.toMinutes(),
          Map.of());
    } catch (BBjAdminException | UnknownHostException | RuntimeException e) {
      throw toFailure(CallKind.SIGN_IN, e, password);
    }
  }

  private String fetchCodeToken(String challengeToken, String code) {
    try {
      return BBjAdminFactory.getAuthTokenWithCode(getAddress(), port, ssl, timeoutMillis,
          challengeToken, code, truststore, truststorePassword, tokenLifetime.toMinutes(),
          Map.of());
    } catch (BBjAdminException | UnknownHostException | RuntimeException e) {
      throw toFailure(CallKind.SIGN_IN, e, challengeToken, code);
    }
  }

  private BBjSession createSession(String token, Instant start, String... secrets) {
    try {
      var principal = sendCall(token, admin -> readPrincipal(admin, token));

      return new BBjSession(principal, token, start.plus(tokenLifetime));
    } catch (BBjAdminException | UnknownHostException | RuntimeException e) {
      String[] hidden = Arrays.copyOf(secrets, secrets.length + 1);
      hidden[secrets.length] = token;
      BBjAdminFailure failure = toFailure(CallKind.TOKEN, e, hidden);
      endQuietly(token);

      throw failure;
    }
  }

  private <T> T sendCall(String token, AdminCall<? extends T> call)
      throws BBjAdminException, UnknownHostException {
    BBjAdminBase admin = BBjAdminFactory.getBBjAdmin(getAddress(), port, ssl, timeoutMillis, token,
        null, Locale.ENGLISH, truststore, truststorePassword);
    try {
      return call.apply(admin);
    } finally {
      admin.release();
    }
  }

  private void endQuietly(String token) {
    try {
      sendCall(token, admin -> {
        admin.invalidateToken(token);
        return null;
      });
    } catch (BBjAdminException | UnknownHostException | RuntimeException e) {
      logger.log(Level.DEBUG, "An unused token could not be ended");
    }
  }

  private BBjPrincipal readPrincipal(BBjAdminBase admin, String token) throws BBjAdminException {
    var name = admin.getUser();
    var groups = admin.getSecurityGroupNames();

    var permissions = admin.getSingleUserPermissions(token);
    Set<String> authorities = new HashSet<>();
    for (BBjPermissions permission : BBjPermissions.values()) {
      if (permissions.getBoolean(permission.toString())) {
        authorities.add(permission.toString());
      }
    }

    return new BBjPrincipal(name, Set.copyOf(groups), Set.copyOf(authorities));
  }

  private BBjAdminFailure toFailure(CallKind callKind, Throwable cause, String... secrets) {
    List<Throwable> causes = readCauses(Objects.requireNonNull(cause, "cause"));
    Optional<BBjAdminTwoFactorException> twoFactor = findTwoFactorException(causes);
    String[] hidden = Arrays.copyOf(secrets, secrets.length + 2);
    hidden[secrets.length] = truststorePassword;
    hidden[secrets.length + 1] = twoFactor.map(BBjAdminTwoFactorException::getChallenge)
        .map(BBjAdminTwoFactorChallenge::getChallengeToken).orElse(null);
    String detail = createDetail(causes, hidden);
    if (twoFactor.isPresent()) {
      return toTwoFactorFailure(twoFactor.get(), detail);
    }

    BBjAdminFailure.Kind kind = cause instanceof BBjAdminException ? findKind(callKind, causes)
        : BBjAdminFailure.Kind.UNAVAILABLE;

    return new BBjAdminFailure(kind, formatMessage(kind, detail));
  }

  private BBjAdminFailure toTwoFactorFailure(BBjAdminTwoFactorException exception, String detail) {
    BBjAdminFailure.Kind kind = findTwoFactorKind(exception.getReason());
    BBjAdminTwoFactorChallenge challenge = exception.getChallenge();
    if (kind != BBjAdminFailure.Kind.TWO_FACTOR_REQUIRED || challenge == null) {
      return new BBjAdminFailure(kind, formatMessage(kind, detail));
    }

    Optional<BBjTwoFactorMethod> method = findMethod(challenge.getMethod());
    if (method.isEmpty()) {
      return new BBjAdminFailure(BBjAdminFailure.Kind.UNAVAILABLE,
          formatMessage(BBjAdminFailure.Kind.UNAVAILABLE, detail));
    }

    BBjTwoFactorChallenge converted = new BBjTwoFactorChallenge(method.get(),
        clock.instant().plusSeconds(challenge.getExpiresIn()), challenge.getAttemptsRemaining());
    BBjPendingChallenge pending = new BBjPendingChallenge(challenge.getChallengeToken(), converted);

    return new BBjAdminFailure(pending, formatMessage(kind, detail));
  }

  private static List<Throwable> readCauses(Throwable cause) {
    Set<Throwable> seen = Collections.newSetFromMap(new IdentityHashMap<>());
    List<Throwable> causes = new ArrayList<>();
    Throwable current = cause;
    while (current != null && causes.size() < MAX_CAUSES && seen.add(current)) {
      causes.add(current);
      current = current.getCause();
    }

    return causes;
  }

  private static BBjAdminFailure.Kind findKind(CallKind callKind, List<Throwable> causes) {
    List<String> messages = causes.stream().map(Throwable::getMessage).filter(Objects::nonNull)
        .map(message -> message.toLowerCase(Locale.ROOT)).toList();
    boolean refusedLogin = messages.stream()
        .anyMatch(message -> message.stripLeading().startsWith(REFUSED_LOGIN_PREFIX));
    if (refusedLogin && callKind == CallKind.TOKEN) {
      return BBjAdminFailure.Kind.TOKEN_REJECTED;
    }

    String text = String.join("\n", messages);
    for (KnownMessage known : KnownMessage.values()) {
      if (text.contains(known.text)) {
        return known.kind;
      }
    }

    return refusedLogin ? BBjAdminFailure.Kind.TOKEN_REJECTED : BBjAdminFailure.Kind.UNAVAILABLE;
  }

  private static Optional<BBjAdminTwoFactorException> findTwoFactorException(
      List<Throwable> causes) {
    return causes.stream().filter(BBjAdminTwoFactorException.class::isInstance)
        .map(BBjAdminTwoFactorException.class::cast).findFirst();
  }

  private static BBjAdminFailure.Kind findTwoFactorKind(int reason) {
    return switch (reason) {
      case REASON_CODE_REQUIRED, REASON_WRONG_CODE -> BBjAdminFailure.Kind.TWO_FACTOR_REQUIRED;
      case REASON_TOO_MANY_ATTEMPTS -> BBjAdminFailure.Kind.THROTTLED;
      case REASON_SIGN_IN_AGAIN -> BBjAdminFailure.Kind.CHALLENGE_EXPIRED;
      case REASON_INVALID_REQUEST, REASON_EMAIL_FAILED -> BBjAdminFailure.Kind.UNAVAILABLE;
      default -> BBjAdminFailure.Kind.INVALID_CREDENTIALS;
    };
  }

  private static Optional<BBjTwoFactorMethod> findMethod(String method) {
    return switch (method) {
      case BBjAdminTwoFactorChallenge.METHOD_TOTP -> Optional.of(BBjTwoFactorMethod.TOTP);
      case BBjAdminTwoFactorChallenge.METHOD_EMAIL -> Optional.of(BBjTwoFactorMethod.EMAIL);
      default -> Optional.empty();
    };
  }

  private static String formatMessage(BBjAdminFailure.Kind kind, String detail) {
    return getPrefix(kind) + ": " + detail;
  }

  private static String getPrefix(BBjAdminFailure.Kind kind) {
    return switch (kind) {
      case INVALID_CREDENTIALS -> "BBj Admin API refused the credentials";
      case TWO_FACTOR_REQUIRED -> "BBj Admin API requires a 2-factor code";
      case CHALLENGE_EXPIRED -> "BBj Admin API ended the 2-factor challenge";
      case THROTTLED -> "BBj Admin API blocks 2-factor code checks for now";
      case TOKEN_REJECTED -> "BBj Admin API refused the token";
      case UNAVAILABLE -> "BBj Admin API is unavailable";
    };
  }

  private static String createDetail(List<Throwable> causes, String[] secrets) {
    List<String> entries = new ArrayList<>();
    for (Throwable cause : causes) {
      String entry = formatEntry(cause);
      if (entries.isEmpty() || !entries.getLast().equals(entry)) {
        entries.add(entry);
      }
    }

    String detail = hideSecrets(String.join(ENTRY_SEPARATOR, entries), secrets);
    StringBuilder clean = new StringBuilder(detail.length());
    detail.chars().forEach(character -> clean
        .append(character < FIRST_PRINTABLE || character == DELETE ? ' ' : (char) character));

    return clean.length() > MAX_DETAIL_LENGTH ? clean.substring(0, MAX_DETAIL_LENGTH)
        : clean.toString();
  }

  private static String formatEntry(Throwable cause) {
    String name = cause.getClass().getSimpleName();
    if (name.isEmpty()) {
      name = cause.getClass().getName();
    }

    String message = cause.getMessage();

    return message == null || message.isBlank() ? name : name + ": " + message;
  }

  private static String hideSecrets(String text, String... secrets) {
    String hidden = text;
    if (secrets != null) {
      List<String> ordered =
          Arrays.stream(secrets).filter(secret -> secret != null && !secret.isEmpty()).distinct()
              .sorted(Comparator.comparingInt(String::length).reversed()).toList();
      for (String secret : ordered) {
        hidden = hidden.replace(secret, MASK);
      }
    }

    return TOKEN_SHAPE.matcher(hidden).replaceAll(MASK);
  }

  /**
   * A call on an Admin API connection that returns a value.
   *
   * @param <T> the type of the value
   */
  @FunctionalInterface
  private interface AdminCall<T> {
    T apply(BBjAdminBase admin) throws BBjAdminException;
  }

  private enum CallKind {
    SIGN_IN, TOKEN
  }

  private enum KnownMessage {
    INVALID_PASSWORD("invalid username/password",
        BBjAdminFailure.Kind.INVALID_CREDENTIALS), CODE_REQUIRED(
            "2-factor authentication code required",
            BBjAdminFailure.Kind.TWO_FACTOR_REQUIRED), TOKEN_EXPIRED(
                "authentication token is expired",
                BBjAdminFailure.Kind.TOKEN_REJECTED), TOKEN_UNVERIFIED(
                    "unable to verify authentication token", BBjAdminFailure.Kind.TOKEN_REJECTED);

    private final String text;
    private final BBjAdminFailure.Kind kind;

    KnownMessage(String text, BBjAdminFailure.Kind kind) {
      this.text = text;
      this.kind = kind;
    }
  }
}

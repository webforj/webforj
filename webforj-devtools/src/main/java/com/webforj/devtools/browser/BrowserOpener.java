package com.webforj.devtools.browser;

import java.io.IOException;
import java.net.URI;
import java.util.List;
import java.util.Locale;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.CompletionStage;

/**
 * Opens an address in the default browser of the operating system.
 *
 * <p>
 * The browser is opened by the command the operating system has for it, so it works in a headless
 * Java process.
 * </p>
 *
 * @author Hyyan Abo Fakher
 * @since 26.10
 */
public final class BrowserOpener {
  private static final System.Logger logger = System.getLogger(BrowserOpener.class.getName());
  private final String osName;
  private final CommandStarter starter;

  /**
   * Creates an opener for the operating system this process runs on.
   */
  public BrowserOpener() {
    this(System.getProperty("os.name", ""),
        command -> new ProcessBuilder(command).redirectErrorStream(true)
            .redirectOutput(ProcessBuilder.Redirect.DISCARD).start().onExit()
            .thenApply(Process::exitValue));
  }

  BrowserOpener(String osName, CommandStarter starter) {
    this.osName = osName;
    this.starter = starter;
  }

  /**
   * Opens the given address in the default browser.
   *
   * <p>
   * The call does not wait for the command of the operating system. The returned stage completes
   * once the command ended, which on some systems is when the browser closes.
   * </p>
   *
   * @param address the address to open
   *
   * @return a stage that completes with true when the command ended without an error, and with
   *         false when the system has no command, the command did not start or it reported an error
   */
  public CompletionStage<Boolean> open(URI address) {
    List<String> command = findCommand(address);
    if (command.isEmpty()) {
      logger.log(System.Logger.Level.WARNING,
          "Cannot open the browser on the operating system '" + osName + "'");

      return CompletableFuture.completedFuture(false);
    }

    try {
      return starter.start(command).thenApply(exitCode -> {
        if (exitCode != 0) {
          logger.log(System.Logger.Level.WARNING, "The command '" + String.join(" ", command)
              + "' could not open the browser, it ended with the code " + exitCode);
        }

        return exitCode == 0;
      });
    } catch (IOException e) {
      logger.log(System.Logger.Level.WARNING,
          "Could not open the browser with the command '" + String.join(" ", command) + "'", e);

      return CompletableFuture.completedFuture(false);
    }
  }

  List<String> findCommand(URI address) {
    String os = osName.toLowerCase(Locale.ROOT);
    if (os.contains("mac") || os.contains("darwin")) {
      return List.of("open", address.toString());
    }

    if (os.contains("windows")) {
      return List.of("rundll32", "url.dll,FileProtocolHandler", address.toString());
    }

    if (os.contains("linux")) {
      return List.of("xdg-open", address.toString());
    }

    return List.of();
  }

  /**
   * Starts a command of the operating system.
   *
   * @since 26.10
   */
  @FunctionalInterface
  interface CommandStarter {

    /**
     * Starts the given command.
     *
     * @param command the command and its arguments
     *
     * @return a stage that completes with the exit code of the command
     * @throws IOException if the command cannot be started
     */
    CompletionStage<Integer> start(List<String> command) throws IOException;
  }
}

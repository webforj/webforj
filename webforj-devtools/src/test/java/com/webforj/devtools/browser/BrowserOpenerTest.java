package com.webforj.devtools.browser;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.IOException;
import java.net.URI;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CompletableFuture;
import java.util.stream.Stream;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.MethodSource;

class BrowserOpenerTest {
  private static final URI ADDRESS = URI.create("http://localhost:8080/app");

  @ParameterizedTest
  @MethodSource("commands")
  void shouldStartTheCommandOfTheOperatingSystem(String osName, List<String> expected) {
    List<List<String>> started = new ArrayList<>();
    BrowserOpener opener = new BrowserOpener(osName, command -> {
      started.add(command);

      return CompletableFuture.completedFuture(0);
    });

    boolean opened = opener.open(ADDRESS).toCompletableFuture().join();

    assertTrue(opened);
    assertEquals(List.of(expected), started);
  }

  @Test
  void shouldReportThatTheCommandDidNotStart() {
    BrowserOpener opener = new BrowserOpener("Linux", command -> {
      throw new IOException("no such command");
    });

    assertFalse(opener.open(ADDRESS).toCompletableFuture().join());
  }

  @Test
  void shouldReportThatTheCommandEndedWithAnError() {
    BrowserOpener opener =
        new BrowserOpener("Linux", command -> CompletableFuture.completedFuture(3));

    assertFalse(opener.open(ADDRESS).toCompletableFuture().join());
  }

  @Test
  void shouldNotWaitForTheCommandToEnd() {
    CompletableFuture<Integer> running = new CompletableFuture<>();
    BrowserOpener opener = new BrowserOpener("Linux", command -> running);

    CompletableFuture<Boolean> opened = opener.open(ADDRESS).toCompletableFuture();
    boolean doneWhileRunning = opened.isDone();
    running.complete(0);

    assertFalse(doneWhileRunning);
    assertTrue(opened.join());
  }

  @Test
  void shouldStartNoCommandOnAnotherOperatingSystem() {
    List<List<String>> started = new ArrayList<>();
    BrowserOpener opener = new BrowserOpener("FreeBSD", command -> {
      started.add(command);

      return CompletableFuture.completedFuture(0);
    });

    assertFalse(opener.open(ADDRESS).toCompletableFuture().join());
    assertTrue(started.isEmpty());
  }

  private static Stream<Arguments> commands() {
    return Stream.of(Arguments.of("Mac OS X", List.of("open", "http://localhost:8080/app")),
        Arguments.of("Windows 11",
            List.of("rundll32", "url.dll,FileProtocolHandler", "http://localhost:8080/app")),
        Arguments.of("Darwin", List.of("open", "http://localhost:8080/app")),
        Arguments.of("Linux", List.of("xdg-open", "http://localhost:8080/app")));
  }
}

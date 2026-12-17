package com.webforj.minify.common;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

/**
 * Unit tests for ResourceResolver.
 *
 * @author Kevin Hagel
 */
class ResourceResolverTest {

  @TempDir
  Path tempDir;

  private ResourceResolver resolver;

  @BeforeEach
  void setUp() {
    resolver = new ResourceResolver(tempDir);
  }

  @Test
  void testWsProtocol() throws IOException {
    Path staticDir = tempDir.resolve("static");
    Files.createDirectories(staticDir);
    Path jsDir = staticDir.resolve("js");
    Files.createDirectories(jsDir);

    Path resolved = resolver.resolve("ws://js/test.js");

    assertEquals(jsDir.resolve("test.js").toAbsolutePath().normalize(), resolved);
  }

  @Test
  void testContextProtocol() throws IOException {
    Path cssDir = tempDir.resolve("css");
    Files.createDirectories(cssDir);

    Path resolved = resolver.resolve("context://css/test.css");

    assertEquals(cssDir.resolve("test.css").toAbsolutePath().normalize(), resolved);
  }

  @Test
  void testNoProtocol() {
    // URLs without protocols should be rejected with clear error message
    IllegalArgumentException exception = assertThrows(IllegalArgumentException.class, () -> {
      resolver.resolve("css/test.css");
    });

    assertTrue(exception.getMessage().contains("URL without protocol cannot be resolved"));
    assertTrue(exception.getMessage().contains("Use ws:// or context://"));
  }

  @ParameterizedTest(name = "prevent traversal by url {0}")
  @ValueSource(strings = {"context://../../../etc/passwd", "ws://../../../etc/passwd",
      "webserver://../../../etc/passwd"})
  void testDirectoryTraversalPrevention(String url) {
    // Attempt to escape resources root
    SecurityException exception = assertThrows(SecurityException.class, () -> {
      resolver.resolve(url);
    });

    assertTrue(exception.getMessage().contains("Path traversal detected"));
  }

  @Test
  void testWebserverProtocol() throws IOException {
    Path staticDir = tempDir.resolve("static");
    Files.createDirectories(staticDir);
    Path cssDir = staticDir.resolve("css");
    Files.createDirectories(cssDir);

    Path resolved = resolver.resolve("webserver://css/app.css");

    assertEquals(cssDir.resolve("app.css").toAbsolutePath().normalize(), resolved);
  }

  @Test
  void testWebserverAndWsResolveIdentically() throws IOException {
    Path staticDir = tempDir.resolve("static");
    Files.createDirectories(staticDir);
    Path jsDir = staticDir.resolve("js");
    Files.createDirectories(jsDir);

    Path wsResolved = resolver.resolve("ws://js/app.js");
    Path webserverResolved = resolver.resolve("webserver://js/app.js");

    assertEquals(wsResolved, webserverResolved);
  }

  @Test
  void testUnknownProtocol() {
    IllegalArgumentException exception = assertThrows(IllegalArgumentException.class, () -> {
      resolver.resolve("unknown://test.css");
    });

    assertTrue(exception.getMessage().contains("Unknown protocol"));
  }

  @Test
  void testNestedDirectories() throws IOException {
    Path staticDir = tempDir.resolve("static");
    Files.createDirectories(staticDir);
    Path nestedDir = staticDir.resolve("components").resolve("buttons");
    Files.createDirectories(nestedDir);

    Path resolved = resolver.resolve("ws://components/buttons/style.css");

    assertEquals(nestedDir.resolve("style.css").toAbsolutePath().normalize(), resolved);
  }
}

package com.webforj.devtools.craftforj.docs.resolver;

import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

import com.webforj.devtools.craftforj.docs.model.DocsQuery;
import java.util.stream.Stream;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.MethodSource;

class CustomDocsResolverTest {

  private CustomDocsResolver resolver;

  @BeforeEach
  void setUp() {
    resolver = new CustomDocsResolver();
  }

  @Test
  void shouldLoadCustomDocsByServerComponent() {
    DocsQuery request = new DocsQuery("com.example.TestComponent", null);
    String result = resolver.resolve(request);

    assertNotNull(result);
    assertTrue(result.contains("title: Test Component"));
    assertTrue(result.contains("This is a custom documentation file for testing."));
  }

  @Test
  void shouldLoadCustomDocsByClientComponent() {
    DocsQuery request = new DocsQuery(null, "test-client-component");
    String result = resolver.resolve(request);

    assertNotNull(result);
    assertTrue(result.contains("title: Test Client Component"));
    assertTrue(result.contains("Custom docs loaded by client component name."));
  }

  @Test
  void shouldPreferServerComponentOverClientComponent() {
    // Both exist, but server component should be tried first
    DocsQuery request = new DocsQuery("com.example.TestComponent", "test-client-component");
    String result = resolver.resolve(request);

    assertNotNull(result);
    // Should get server component docs
    assertTrue(result.contains("title: Test Component"));
  }

  @Test
  void shouldFallbackToClientComponentWhenServerNotFound() {
    DocsQuery request = new DocsQuery("com.example.NonExistent", "test-client-component");
    String result = resolver.resolve(request);

    assertNotNull(result);
    // Should get client component docs
    assertTrue(result.contains("title: Test Client Component"));
  }

  @ParameterizedTest
  @MethodSource("getUnresolvableQueries")
  void shouldReturnNullWhenNoCustomDocsExist(String serverComponent, String clientComponent) {
    DocsQuery request = new DocsQuery(serverComponent, clientComponent);
    String result = resolver.resolve(request);

    assertNull(result);
  }

  private static Stream<Arguments> getUnresolvableQueries() {
    return Stream.of(Arguments.of("com.example.NonExistent", "non-existent"),
        Arguments.of(null, "non-existent"), Arguments.of("", "non-existent"),
        Arguments.of(null, null));
  }
}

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

class HtmlElementResolverTest {

  private HtmlElementResolver resolver;

  @BeforeEach
  void setUp() {
    resolver = new HtmlElementResolver();
  }

  @Test
  void shouldResolveHtmlElement() {
    DocsQuery request = new DocsQuery(null, "div");
    String result = resolver.resolve(request);

    assertNotNull(result);
    assertTrue(result.contains("title: <div>"));
    assertTrue(result.contains("developer.mozilla.org"));
  }

  @ParameterizedTest
  @MethodSource("getUnresolvableQueries")
  void shouldReturnNullForNonHtmlElement(String serverComponent, String clientComponent) {
    DocsQuery request = new DocsQuery(serverComponent, clientComponent);
    String result = resolver.resolve(request);

    assertNull(result);
  }

  private static Stream<Arguments> getUnresolvableQueries() {
    return Stream.of(Arguments.of(null, "dwc-button"), Arguments.of(null, "my-component"),
        Arguments.of("com.example.Test", null), Arguments.of("com.example.Test", ""));
  }
}

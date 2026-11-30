package com.webforj.component.table.renderer;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.stream.Stream;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.MethodSource;

class ImageRendererTest {

  @Test
  void shouldBuildDefault() {
    ImageRenderer<String> r = new ImageRenderer<>();
    String html = r.build();
    assertTrue(html.contains("<img"));
    assertTrue(html.contains("src='<%- cell.value %>'"));
    assertTrue(html.contains("display:block"));
    assertTrue(html.contains("vertical-align:middle"));
    assertTrue(html.contains("max-height:100%"));
  }

  @Test
  void shouldBuildWithSrc() {
    ImageRenderer<String> r = new ImageRenderer<>("https://example.com/img.png");
    String html = r.build();
    assertTrue(html.contains("src='https://example.com/img.png'"));
    assertFalse(html.contains("<%- cell.value %>"));
  }

  @Test
  void shouldBuildWithSrcAndAlt() {
    ImageRenderer<String> r = new ImageRenderer<>("https://example.com/img.png", "Logo");
    String html = r.build();
    assertTrue(html.contains("src='https://example.com/img.png'"));
    assertTrue(html.contains("alt='Logo'"));
  }

  @Test
  void shouldBuildWithDimensions() {
    ImageRenderer<String> r = new ImageRenderer<>();
    r.setWidth("40px").setHeight("40px");
    String html = r.build();
    assertTrue(html.contains("width:40px"));
    assertTrue(html.contains("height:40px"));
    assertTrue(html.contains("display:block"));
    assertTrue(html.contains("max-height:100%"));
  }

  @Test
  void shouldBindSrcToCellValueWhenNotSet() {
    ImageRenderer<String> r = new ImageRenderer<>();
    r.setAlt("Thumbnail");
    String html = r.build();
    assertTrue(html.contains("src='<%- cell.value %>'"));
    assertTrue(html.contains("alt='Thumbnail'"));
  }

  @Test
  void shouldBuildWithTemplateExpressionInSrc() {
    ImageRenderer<String> r = new ImageRenderer<>();
    r.setSrc("https://placehold.co/40x40?text=<%= cell.value %>");
    String html = r.build();
    assertTrue(html.contains("src='https://placehold.co/40x40?text=<%= cell.value %>'"));
  }

  @Test
  void shouldBuildNothingForEmptyValue() {
    ImageRenderer<String> r = new ImageRenderer<>();
    String html = r.build();
    assertTrue(html.startsWith("<% if (cell.value != null && cell.value !== '') { %>"));
    assertTrue(html.endsWith("<% } %>"));
  }

  @Test
  void shouldBuildAlwaysWithOwnSrc() {
    ImageRenderer<String> r = new ImageRenderer<>("logo.png");
    assertFalse(r.build().contains("cell.value != null"));
  }

  @ParameterizedTest
  @MethodSource("createAltWithReservedCharacter")
  void shouldEscapeReservedCharacterInAlt(String alt, String escapedAlt) {
    ImageRenderer<String> r = new ImageRenderer<>("logo.png", alt);
    String expected = """
        <img
          src='logo.png' alt='%2$s' style='display:block;vertical-align:middle;max-height:100%%'
          data-k='%1$s'
          data-c='<%%= cell.column.key %%>'
          data-i='<%%= cell.row.key %%>'
          onclick="this.getRootNode().host['__%1$s__'](this)">
         \s
        </img>
        """.formatted(r.getKey(), escapedAlt);
    assertEquals(expected, r.build());
  }

  @Test
  void shouldKeepTemplateExpressionInSrcUnchanged() {
    ImageRenderer<String> r = new ImageRenderer<>();
    r.setSrc("https://example.com/<%- cell.row.getValue('id') %>.png");
    String expected = """
        <img
          src='https://example.com/<%%- cell.row.getValue('id') %%>.png' \
        style='display:block;vertical-align:middle;max-height:100%%'
          data-k='%1$s'
          data-c='<%%= cell.column.key %%>'
          data-i='<%%= cell.row.key %%>'
          onclick="this.getRootNode().host['__%1$s__'](this)">
         \s
        </img>
        """.formatted(r.getKey());
    assertEquals(expected, r.build());
  }

  @Test
  void shouldKeepDollarTemplateExpressionInAltUnchanged() {
    ImageRenderer<String> r =
        new ImageRenderer<>("logo.png", "Tom's ${cell.row.getValue('name')}");
    String expected = """
        <img
          src='logo.png' alt='Tom&apos;s ${cell.row.getValue('name')}' \
        style='display:block;vertical-align:middle;max-height:100%%'
          data-k='%1$s'
          data-c='<%%= cell.column.key %%>'
          data-i='<%%= cell.row.key %%>'
          onclick="this.getRootNode().host['__%1$s__'](this)">
         \s
        </img>
        """.formatted(r.getKey());
    assertEquals(expected, r.build());
  }

  @Test
  void shouldEscapeTextAroundTemplateExpressionInAlt() {
    ImageRenderer<String> r = new ImageRenderer<>("logo.png", "O'Brien <%- cell.value %> & Co");
    String expected = """
        <img
          src='logo.png' alt='O&apos;Brien <%%- cell.value %%> &amp; Co' \
        style='display:block;vertical-align:middle;max-height:100%%'
          data-k='%1$s'
          data-c='<%%= cell.column.key %%>'
          data-i='<%%= cell.row.key %%>'
          onclick="this.getRootNode().host['__%1$s__'](this)">
         \s
        </img>
        """.formatted(r.getKey());
    assertEquals(expected, r.build());
  }

  private static Stream<Arguments> createAltWithReservedCharacter() {
    return Stream.of(Arguments.of("O'Brien", "O&apos;Brien"),
        Arguments.of("Say \"hi\"", "Say &quot;hi&quot;"), Arguments.of("a < b", "a &lt; b"),
        Arguments.of("Tom & Jerry", "Tom &amp; Jerry"));
  }
}

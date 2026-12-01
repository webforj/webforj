package com.webforj.component.table.renderer;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

import com.webforj.component.badge.BadgeTheme;
import java.awt.Color;
import org.junit.jupiter.api.Test;

class BadgeRendererTest {

  @Test
  void shouldBuildDefault() {
    BadgeRenderer<String> r = new BadgeRenderer<>();
    String html = r.build();
    assertTrue(html.contains("<dwc-badge"));
    assertTrue(html.contains("</dwc-badge>"));
    assertTrue(html.contains("<%- cell.value %>"));
    assertTrue(html.contains("expanse=''"));
  }

  @Test
  void shouldBuildWithContentAndTheme() {
    BadgeRenderer<String> r = new BadgeRenderer<>("Active", BadgeTheme.SUCCESS);
    String html = r.build();
    assertTrue(html.contains("Active"));
    assertTrue(html.contains("theme='success'"));
  }

  @Test
  void shouldBuildWithThemeOnly() {
    BadgeRenderer<String> r = new BadgeRenderer<>(BadgeTheme.PRIMARY);
    String html = r.build();
    assertTrue(html.contains("theme='primary'"));
    assertTrue(html.contains("<%- cell.value %>"));
  }

  @Test
  void shouldBuildWithColor() {
    BadgeRenderer<String> r = new BadgeRenderer<>();
    r.setColor(new Color(255, 87, 51));
    assertTrue(r.build().contains("style='--dwc-badge-seed:#ff5733'"));
  }

  @Test
  void shouldRemoveColorWhenNull() {
    BadgeRenderer<String> r = new BadgeRenderer<>();
    r.setColor(new Color(255, 87, 51));
    r.setColor(null);
    assertNull(r.getColor());
    assertFalse(r.build().contains("style="));
  }

  @Test
  void shouldBuildWithIcon() {
    BadgeRenderer<String> r = new BadgeRenderer<>("Active");
    r.setIcon(new TestIconDefinition("edit", "tabler"));
    String html = r.build();
    assertTrue(html.contains("<dwc-icon name='edit' pool='tabler'></dwc-icon>"));
    assertTrue(html.contains("Active"));
  }

  @Test
  void shouldNotBuildIconWhenNull() {
    BadgeRenderer<String> r = new BadgeRenderer<>("Active");
    r.setIcon(new TestIconDefinition("edit", "tabler"));
    r.setIcon(null);
    assertNull(r.getIcon());
    assertFalse(r.build().contains("dwc-icon"));
  }

  @Test
  void shouldBuildNothingForEmptyValue() {
    BadgeRenderer<String> r = new BadgeRenderer<>();
    String html = r.build();
    assertTrue(html.startsWith("<% if (cell.value != null && cell.value !== '') { %>"));
    assertTrue(html.endsWith("<% } %>"));
  }

  @Test
  void shouldBuildAlwaysWithOwnContent() {
    BadgeRenderer<String> r = new BadgeRenderer<>("New");
    assertFalse(r.build().contains("cell.value != null"));
  }

  @Test
  void shouldPlaceIconAtContentWhenContentEqualsTagName() {
    BadgeRenderer<String> r = new BadgeRenderer<>("dwc-badge");
    r.setIcon(new TestIconDefinition("edit", "tabler"));
    String expected = """
        <dwc-badge
          expanse=''
          data-k='%1$s'
          data-c='<%%= cell.column.key %%>'
          data-i='<%%= cell.row.key %%>'
          onclick="this.getRootNode().host['__%1$s__'](this)">
          <dwc-icon name='edit' pool='tabler'></dwc-icon> dwc-badge
        </dwc-badge>
        """.formatted(r.getKey());
    assertEquals(expected, r.build());
  }

  @Test
  void shouldPlaceIconAtContentWhenContentEqualsAttributeValue() {
    BadgeRenderer<String> r = new BadgeRenderer<>("success", BadgeTheme.SUCCESS);
    r.setIcon(new TestIconDefinition("edit", "tabler"));
    String expected = """
        <dwc-badge
          theme='success' expanse=''
          data-k='%1$s'
          data-c='<%%= cell.column.key %%>'
          data-i='<%%= cell.row.key %%>'
          onclick="this.getRootNode().host['__%1$s__'](this)">
          <dwc-icon name='edit' pool='tabler'></dwc-icon> success
        </dwc-badge>
        """.formatted(r.getKey());
    assertEquals(expected, r.build());
  }

  @Test
  void shouldEscapeApostropheInIconName() {
    BadgeRenderer<String> r = new BadgeRenderer<>("Active");
    r.setIcon(new TestIconDefinition("it's", "tabler"));
    String expected = """
        <dwc-badge
          expanse=''
          data-k='%1$s'
          data-c='<%%= cell.column.key %%>'
          data-i='<%%= cell.row.key %%>'
          onclick="this.getRootNode().host['__%1$s__'](this)">
          <dwc-icon name='it&apos;s' pool='tabler'></dwc-icon> Active
        </dwc-badge>
        """.formatted(r.getKey());
    assertEquals(expected, r.build());
  }
}

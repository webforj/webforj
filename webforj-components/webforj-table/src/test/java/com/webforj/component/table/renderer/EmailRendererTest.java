package com.webforj.component.table.renderer;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

import com.webforj.component.Theme;
import com.webforj.component.icons.TablerIcon;
import org.junit.jupiter.api.Test;

class EmailRendererTest {

  @Test
  void shouldBuildWithDefaultIcon() {
    EmailRenderer<String> r = new EmailRenderer<>();
    String html = r.build();
    assertTrue(html.contains("<a"));
    assertTrue(html.contains("</a>"));
    assertTrue(html.contains("<%- 'mailto:' + cell.value %>"));
    assertTrue(html.contains("tabindex='-1'"));
    assertTrue(html.contains("<dwc-icon name='mail' pool='tabler' theme='primary'></dwc-icon>"));
    assertTrue(html.contains("color:inherit;text-decoration:none"));
  }

  @Test
  void shouldBuildWithCustomIcon() {
    EmailRenderer<String> r = new EmailRenderer<>(new TestIconDefinition("envelope", "custom"));
    String html = r.build();
    assertTrue(
        html.contains("<dwc-icon name='envelope' pool='custom' theme='primary'></dwc-icon>"));
    assertTrue(html.contains("<%- 'mailto:' + cell.value %>"));
  }

  @Test
  void shouldBuildWithReplacedIcon() {
    EmailRenderer<String> r = new EmailRenderer<>();
    r.setIcon(new TestIconDefinition("at", "custom"));
    String html = r.build();
    assertTrue(html.contains("<dwc-icon name='at' pool='custom' theme='primary'></dwc-icon>"));
  }

  @Test
  void shouldResetIconThemeToPrimaryWhenReplacedIconHasDefaultTheme() {
    EmailRenderer<String> r = new EmailRenderer<>(TablerIcon.create("mail").setTheme(Theme.DANGER));
    assertTrue(
        r.build().contains("<dwc-icon name='mail' pool='tabler' theme='danger'></dwc-icon>"));

    r.setIcon(TablerIcon.create("at"));
    assertTrue(r.build().contains("<dwc-icon name='at' pool='tabler' theme='primary'></dwc-icon>"));
  }

  @Test
  void shouldSetAndGetIcon() {
    EmailRenderer<String> r = new EmailRenderer<>();
    assertNotNull(r.getIcon());

    TestIconDefinition icon = new TestIconDefinition("at", "custom");
    r.setIcon(icon);
    assertEquals(icon, r.getIcon());
  }

  @Test
  void shouldBuildNothingForEmptyValue() {
    EmailRenderer<String> r = new EmailRenderer<>();
    String html = r.build();
    assertTrue(html.startsWith("<% if (cell.value != null && cell.value !== '') { %>"));
    assertTrue(html.endsWith("<% } %>"));
  }
}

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

  @Test
  void shouldPlaceIconAtContentWhenContentEqualsTagName() {
    EmailRenderer<String> r = new EmailRenderer<>();
    r.setContent("a");
    String expected = """
        <%% if (cell.value != null && cell.value !== '') { %%><a
          tabindex='-1' style='color:inherit;text-decoration:none' href='<%%- 'mailto:' + \
        cell.value %%>'
          data-k='%1$s'
          data-c='<%%= cell.column.key %%>'
          data-i='<%%= cell.row.key %%>'
          onclick="this.getRootNode().host['__%1$s__'](this)">
          <dwc-icon name='mail' pool='tabler' theme='primary'></dwc-icon> a
        </a>
        <%% } %%>""".formatted(r.getKey());
    assertEquals(expected, r.build());
  }

  @Test
  void shouldPlaceIconAtContentWhenContentEqualsAttributeValue() {
    EmailRenderer<String> r = new EmailRenderer<>();
    r.setAttribute("title", "<%- cell.value %>");
    String expected = """
        <%% if (cell.value != null && cell.value !== '') { %%><a
          tabindex='-1' style='color:inherit;text-decoration:none' href='<%%- 'mailto:' + \
        cell.value %%>' title='<%%- cell.value %%>'
          data-k='%1$s'
          data-c='<%%= cell.column.key %%>'
          data-i='<%%= cell.row.key %%>'
          onclick="this.getRootNode().host['__%1$s__'](this)">
          <dwc-icon name='mail' pool='tabler' theme='primary'></dwc-icon> <%%- cell.value %%>
        </a>
        <%% } %%>""".formatted(r.getKey());
    assertEquals(expected, r.build());
  }

  @Test
  void shouldBuildWithoutIconWhenIconIsNull() {
    EmailRenderer<String> r = new EmailRenderer<>();
    r.setIcon(null);
    String expected = """
        <%% if (cell.value != null && cell.value !== '') { %%><a
          tabindex='-1' style='color:inherit;text-decoration:none' href='<%%- 'mailto:' + \
        cell.value %%>'
          data-k='%1$s'
          data-c='<%%= cell.column.key %%>'
          data-i='<%%= cell.row.key %%>'
          onclick="this.getRootNode().host['__%1$s__'](this)">
          <%%- cell.value %%>
        </a>
        <%% } %%>""".formatted(r.getKey());
    assertEquals(expected, r.build());
  }

  @Test
  void shouldKeepHrefExpressionUnchanged() {
    EmailRenderer<String> r = new EmailRenderer<>();
    String expected = """
        <%% if (cell.value != null && cell.value !== '') { %%><a
          tabindex='-1' style='color:inherit;text-decoration:none' \
        href='<%%- 'mailto:' + cell.value %%>'
          data-k='%1$s'
          data-c='<%%= cell.column.key %%>'
          data-i='<%%= cell.row.key %%>'
          onclick="this.getRootNode().host['__%1$s__'](this)">
          <dwc-icon name='mail' pool='tabler' theme='primary'></dwc-icon> <%%- cell.value %%>
        </a>
        <%% } %%>""".formatted(r.getKey());
    assertEquals(expected, r.build());
  }
}

package com.webforj.component.table.renderer;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

import org.junit.jupiter.api.Test;

class PhoneRendererTest {

  @Test
  void shouldBuildWithDefaultIcon() {
    PhoneRenderer<String> r = new PhoneRenderer<>();
    String html = r.build();
    assertTrue(html.contains("<a"));
    assertTrue(html.contains("</a>"));
    assertTrue(html.contains("<%- 'tel:' + cell.value %>"));
    assertTrue(html.contains("tabindex='-1'"));
    assertTrue(html.contains("<dwc-icon name='phone' pool='tabler' theme='primary'></dwc-icon>"));
    assertTrue(html.contains("color:inherit;text-decoration:none"));
  }

  @Test
  void shouldBuildWithCustomIcon() {
    PhoneRenderer<String> r = new PhoneRenderer<>(new TestIconDefinition("phone-call", "custom"));
    String html = r.build();
    assertTrue(
        html.contains("<dwc-icon name='phone-call' pool='custom' theme='primary'></dwc-icon>"));
    assertTrue(html.contains("<%- 'tel:' + cell.value %>"));
  }

  @Test
  void shouldBuildWithReplacedIcon() {
    PhoneRenderer<String> r = new PhoneRenderer<>();
    r.setIcon(new TestIconDefinition("device-mobile", "custom"));
    String html = r.build();
    assertTrue(
        html.contains("<dwc-icon name='device-mobile' pool='custom' theme='primary'></dwc-icon>"));
  }

  @Test
  void shouldSetAndGetIcon() {
    PhoneRenderer<String> r = new PhoneRenderer<>();
    assertNotNull(r.getIcon());

    TestIconDefinition icon = new TestIconDefinition("device-mobile", "custom");
    r.setIcon(icon);
    assertEquals(icon, r.getIcon());
  }

  @Test
  void shouldBuildNothingForEmptyValue() {
    PhoneRenderer<String> r = new PhoneRenderer<>();
    String html = r.build();
    assertTrue(html.startsWith("<% if (cell.value != null && cell.value !== '') { %>"));
    assertTrue(html.endsWith("<% } %>"));
  }

  @Test
  void shouldPlaceIconAtContentWhenContentEqualsTagName() {
    PhoneRenderer<String> r = new PhoneRenderer<>();
    r.setContent("a");
    String expected = """
        <%% if (cell.value != null && cell.value !== '') { %%><a
          tabindex='-1' style='color:inherit;text-decoration:none' href='<%%- 'tel:' + \
        cell.value %%>'
          data-k='%1$s'
          data-c='<%%= cell.column.key %%>'
          data-i='<%%= cell.row.key %%>'
          onclick="this.getRootNode().host['__%1$s__'](this)">
          <dwc-icon name='phone' pool='tabler' theme='primary'></dwc-icon> a
        </a>
        <%% } %%>""".formatted(r.getKey());
    assertEquals(expected, r.build());
  }

  @Test
  void shouldPlaceIconAtContentWhenContentEqualsAttributeValue() {
    PhoneRenderer<String> r = new PhoneRenderer<>();
    r.setAttribute("title", "<%- cell.value %>");
    String expected = """
        <%% if (cell.value != null && cell.value !== '') { %%><a
          tabindex='-1' style='color:inherit;text-decoration:none' href='<%%- 'tel:' + \
        cell.value %%>' title='<%%- cell.value %%>'
          data-k='%1$s'
          data-c='<%%= cell.column.key %%>'
          data-i='<%%= cell.row.key %%>'
          onclick="this.getRootNode().host['__%1$s__'](this)">
          <dwc-icon name='phone' pool='tabler' theme='primary'></dwc-icon> <%%- cell.value %%>
        </a>
        <%% } %%>""".formatted(r.getKey());
    assertEquals(expected, r.build());
  }
}

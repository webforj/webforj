package com.webforj.component;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyBoolean;
import static org.mockito.ArgumentMatchers.anyInt;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import com.basis.bbj.proxies.sysgui.BBjEditBox;
import com.basis.bbj.proxies.sysgui.BBjWindow;
import com.basis.startup.type.BBjException;
import com.google.gson.Gson;
import com.google.gson.TypeAdapter;
import com.google.gson.annotations.JsonAdapter;
import com.google.gson.stream.JsonReader;
import com.google.gson.stream.JsonWriter;
import com.typesafe.config.Config;
import com.webforj.Environment;
import com.webforj.component.event.MouseEnterEvent;
import com.webforj.component.event.MouseExitEvent;
import com.webforj.component.event.RightMouseDownEvent;
import com.webforj.concern.HasHighlightOnFocus;
import com.webforj.dispatcher.EventListener;
import com.webforj.dispatcher.ListenerRegistration;
import com.webforj.exceptions.WebforjRestrictedAccessException;
import com.webforj.exceptions.WebforjRuntimeException;
import java.io.IOException;
import java.util.List;
import org.apache.commons.lang3.reflect.FieldUtils;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Nested;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.EnumSource;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.InjectMocks;
import org.mockito.Mock;
import org.mockito.MockedStatic;
import org.mockito.junit.jupiter.MockitoExtension;

@ExtendWith(MockitoExtension.class)
class DwcComponentTest {
  @Mock
  BBjEditBox control;

  @InjectMocks
  DwcComponentMock component;

  @Test
  @DisplayName("placeholder")
  void placeholder() throws IllegalAccessException {
    ReflectionUtils.nullifyControl(component);
    component.setComponentPlaceholder("placeholder");
    assertEquals("placeholder", component.getComponentPlaceholder());

    assertEquals("placeholder", component.getProperty("placeholder"));
  }

  @Nested
  @DisplayName("ClassNames API")
  class ClassNamesApi {

    @Test
    @DisplayName("Setting classes")
    void settingClasses() throws BBjException {
      component.addClassName("class1", "class2");

      verify(control, times(1)).addClass("class1");
      verify(control, times(1)).addClass("class2");
    }

    @Test
    @DisplayName("Removing classes")
    void removingClasses() throws BBjException {
      component.addClassName("class1", "class2");
      component.removeClassName("class1", "class2");

      verify(control, times(1)).removeClass("class1");
      verify(control, times(1)).removeClass("class2");
    }

    @Test
    @DisplayName("Getting classes")
    void shouldGetClassNames() {
      component.addClassName("class1", "class2", "class3");
      component.removeClassName("class2");

      assertEquals(List.of("class1", "class3"), component.getClassNameList());
    }

    @Test
    @DisplayName("Getting classes returns an unmodifiable list")
    void shouldReturnUnmodifiableClassNames() {
      component.addClassName("class1");
      List<String> classNames = component.getClassNameList();

      assertThrows(UnsupportedOperationException.class, () -> classNames.add("class2"));
    }

    @Test
    @DisplayName("onAttach will re-apply classes without repeating them")
    void shouldNotRepeatClassNamesOnAttach() throws IllegalAccessException {
      ReflectionUtils.nullifyControl(component);
      component.addClassName("class1", "class2");
      ReflectionUtils.unNullifyControl(component, control);
      component.onAttach();
      component.removeClassName("class1");

      assertEquals(List.of("class2"), component.getClassNameList());
    }

    @Test
    @DisplayName("Class names are still known after onAttach")
    void shouldKeepClassNamesOnceAttached() throws BBjException, IllegalAccessException {
      ReflectionUtils.nullifyControl(component);
      component.addClassName("before");
      component.removeClassName("removed");
      ReflectionUtils.unNullifyControl(component, control);
      component.onAttach();
      component.addClassName("after");
      component.removeClassName("gone");

      verify(control, times(1)).addClass("before");
      verify(control, times(1)).removeClass("removed");
      verify(control, times(1)).removeClass("gone");
      assertEquals(List.of("before", "after"), component.getClassNameList());
    }

    @Test
    @DisplayName("Catch BBjException and throw DwcjRuntimeException")
    void catchBbjExceptionAndThrowDwcjRuntimeException() throws BBjException {
      doThrow(BBjException.class).when(control).addClass(anyString());
      assertThrows(WebforjRuntimeException.class, () -> component.addClassName("class1"));

      doThrow(BBjException.class).when(control).removeClass(anyString());
      assertThrows(WebforjRuntimeException.class, () -> component.removeClassName("class1"));
    }
  }

  @Nested
  @DisplayName("Expanse API")
  class ExpanseApi {

    @ParameterizedTest
    @EnumSource(Expanse.class)
    @DisplayName("Setting/getting expanse")
    void settingGettingExpanse(Expanse expanse) throws BBjException {
      component.setExpanse(expanse);
      assertSame(component.getExpanse(), expanse);

      verify(control, times(1)).setProperty("expanse", jsonText(expanse));
      verify(control, times(0)).getProperty("expanse");
    }

    @DisplayName("Setting expanse to null, should set the expanse attribute to empty string")
    @Test
    void settingExpanseToNullShouldSetTheExpanseAttributeToEmptyString() throws BBjException {
      component.setExpanse(null);
      assertEquals(Expanse.NONE, component.getExpanse());

      verify(control, times(1)).setProperty("expanse", "");
      verify(control, times(0)).getProperty("expanse");
    }
  }

  @Nested
  @DisplayName("Theme API")
  class ThemeApi {

    @ParameterizedTest
    @EnumSource(Theme.class)
    @DisplayName("Setting/getting theme")
    void settingGettingExpanse(Theme theme) throws BBjException {
      component.setTheme(theme);
      assertSame(component.getTheme(), theme);

      verify(control, times(1)).setProperty("theme", jsonText(theme));
      verify(control, times(0)).getProperty("theme");
    }

    @DisplayName("Setting theme to null, should set the theme attribute to null")
    @Test
    void settingThemeToNullShouldSetTheThemeAttributeToNull() throws BBjException {
      component.setTheme(null);
      assertNull(component.getTheme());

      verify(control, times(1)).setProperty("theme", "");
      verify(control, times(0)).getProperty("theme");
    }
  }

  @Nested
  @DisplayName("ReadOnly API")
  class ReadOnlyApi {

    @Test
    @DisplayName("Setting/getting readonly when control is null")
    void settingGettingReadOnlyWhenControlIsNull() throws IllegalAccessException, BBjException {
      ReflectionUtils.nullifyControl(component);
      component.setReadOnly(true);
      assertTrue(component.isReadOnly());

      verify(control, times(0)).setEditable(false);
      verify(control, times(0)).isEditable();
    }

    @Test
    @DisplayName("Setting/getting readonly when control is not null")
    void settingGettingReadOnlyWhenControlIsNotNull() throws BBjException {
      when(control.isEditable()).thenReturn(false);
      component.setReadOnly(true);

      assertTrue(component.isReadOnly());

      verify(control, times(1)).setEditable(false);
      verify(control, times(1)).isEditable();
    }

    @Test
    @DisplayName("When control throws BBjException a DwcjRuntimeException is thrown")
    void reThrowDwcjRunTimeException() throws BBjException {
      doThrow(BBjException.class).when(control).setEditable(anyBoolean());
      assertThrows(WebforjRuntimeException.class, () -> component.setReadOnly(true));

      doThrow(BBjException.class).when(control).isEditable();
      assertThrows(WebforjRuntimeException.class, () -> component.isReadOnly());
    }

    @Test
    @DisplayName("onAttach will re-apply readonly changes")
    void onAttachWillReApplyingReadOnlyChanges() throws BBjException, IllegalAccessException {
      component.setReadOnly(true);
      ReflectionUtils.unNullifyControl(component, control);
      component.onAttach();
      verify(control, times(2)).setEditable(false);
    }
  }

  @Nested
  @DisplayName("Attributes API")
  class AttributesApi {

    @Test
    @DisplayName("Setting/getting attributes when control is null")
    void settingGettingAttributesWhenControlIsNull() throws IllegalAccessException, BBjException {
      ReflectionUtils.nullifyControl(component);
      component.setAttribute("key", "value");
      assertSame("value", component.getAttribute("key"));

      verify(control, times(0)).setAttribute("key", "value");
      verify(control, times(0)).getAttribute("key");
    }

    @Test
    @DisplayName("Setting/getting attributes when control is not null")
    void settingGettingAttributesWhenControlIsNotNull() throws BBjException {
      doReturn("value").when(control).getAttribute("key");

      component.setAttribute("key", "value");
      assertSame("value", component.getAttribute("key"));

      verify(control, times(1)).setAttribute("key", "value");
      verify(control, times(1)).getAttribute("key");
    }

    @Test
    @DisplayName("onAttach hands the attributes over to the control and keeps no copy")
    void shouldNotKeepAttributesOnceAttached() throws BBjException, IllegalAccessException {
      ReflectionUtils.nullifyControl(component);
      component.setAttribute("before", "value");
      ReflectionUtils.unNullifyControl(component, control);
      component.onAttach();
      component.setAttribute("after", "value");
      ReflectionUtils.nullifyControl(component);

      verify(control, times(1)).setAttribute("before", "value");
      verify(control, times(1)).setAttribute("after", "value");
      assertNull(component.getAttribute("before"));
      assertNull(component.getAttribute("after"));
    }

    @Test
    @DisplayName("""
        Setting/getting attributes when control throws
        BBjException a DwcjRuntimeException is thrown
        """)
    void settingGettingAttributesWhenControlThrowsBbjException() throws BBjException {
      doThrow(BBjException.class).when(control).setAttribute("key", "value");
      doThrow(BBjException.class).when(control).getAttribute("key");

      assertThrows(WebforjRuntimeException.class, () -> component.setAttribute("key", "value"));
      assertThrows(WebforjRuntimeException.class, () -> component.getAttribute("key"));
    }

    @Test
    @DisplayName("""
        setAttribute will will throw DwcjRestrictedAccessException when
        attribute is restricted
        """)
    void setAttributeWillThrowDwcjRestrictedAccessExceptionWhenAttributeIsRestricted()
        throws IllegalAccessException {
      ReflectionUtils.nullifyControl(component);

      List<String> restrictedAttributes = component.getRestrictedAttributes();
      for (String restrictedAttribute : restrictedAttributes) {
        assertThrows(WebforjRestrictedAccessException.class,
            () -> component.setAttribute(restrictedAttribute, "value"));
      }
    }

    @Test
    @DisplayName("hasAttribute when control is null")
    void hasAttributeWhenControlIsNull() throws IllegalAccessException, BBjException {
      ReflectionUtils.nullifyControl(component);

      assertFalse(component.hasAttribute("key"));
      component.setAttribute("key", "value");
      assertTrue(component.hasAttribute("key"));

      verify(control, times(0)).hasAttribute("key");
    }

    @Test
    @DisplayName("hasAttribute when control is not null")
    void hasAttributeWhenControlIsNotNull() throws BBjException {
      doReturn(true).when(control).hasAttribute("key");

      assertTrue(component.hasAttribute("key"));

      verify(control, times(1)).hasAttribute("key");
    }

    @Test
    @DisplayName("""
        hasAttribute when control throws
        BBjException a DwcjRuntimeException is thrown
        """)
    void hasAttributeWhenControlThrowsBbjException() throws BBjException {
      doThrow(BBjException.class).when(control).hasAttribute("key");
      assertThrows(WebforjRuntimeException.class, () -> component.hasAttribute("key"));
    }

    @Test
    @DisplayName("Remove attribute when control is null")
    void removeAttributeWhenControlIsNull() throws IllegalAccessException, BBjException {
      ReflectionUtils.nullifyControl(component);
      component.setAttribute("key", "value");

      assertSame("value", component.getAttribute("key"));

      component.removeAttribute("key");
      assertSame(null, component.getAttribute("key"));

      verify(control, times(0)).removeAttribute("key");
    }

    @Test
    @DisplayName("Remove attribute when control is not null")
    void removeAttributeWhenControlIsNotNull() throws BBjException {
      doReturn("value").when(control).getAttribute("key");

      component.setAttribute("key", "value");
      assertSame("value", component.getAttribute("key"));

      component.removeAttribute("key");
      verify(control, times(1)).removeAttribute("key");
    }

    @Test
    @DisplayName("""
        Remove attribute when control throws
        BBjException a DwcjRuntimeException is thrown
        """)
    void removeAttributeWhenControlThrowsBbjException() throws BBjException {
      doThrow(BBjException.class).when(control).removeAttribute("key");
      assertThrows(WebforjRuntimeException.class, () -> component.removeAttribute("key"));
    }

    @Test
    @DisplayName("onAttach will re-apply attributes changes")
    void onAttachWillReApplyingAttributesChanges() throws IllegalAccessException, BBjException {
      ReflectionUtils.nullifyControl(component);

      component.setAttribute("key-1", "value-1");
      component.setAttribute("key-2", "value-2");

      ReflectionUtils.unNullifyControl(component, control);
      component.onAttach();

      verify(control, times(1)).setAttribute("key-1", "value-1");
      verify(control, times(1)).setAttribute("key-2", "value-2");
    }
  }

  @Nested
  @DisplayName("Properties API")
  class PropertiesApi {

    @Test
    void shouldNotSendThePropertyClientDefaultOnAttach()
        throws BBjException, IllegalAccessException {
      ReflectionUtils.nullifyControl(component);
      component.setPropertyClientDefault("theme", Theme.DEFAULT);
      component.setTheme(Theme.DEFAULT);
      component.setProperty("other", "value");

      ReflectionUtils.unNullifyControl(component, control);
      component.onAttach();

      verify(control, times(0)).setProperty("theme", Theme.DEFAULT);
      verify(control, times(1)).setProperty("other", "value");
      assertEquals(Theme.DEFAULT, component.getTheme());
    }

    @Test
    void shouldSendAValueOtherThanThePropertyClientDefaultOnAttach()
        throws BBjException, IllegalAccessException {
      ReflectionUtils.nullifyControl(component);
      component.setPropertyClientDefault("theme", Theme.DEFAULT);
      component.setTheme(Theme.DANGER);

      ReflectionUtils.unNullifyControl(component, control);
      component.onAttach();

      verify(control, times(1)).setProperty("theme", "danger");
    }

    @Test
    void shouldNotKeepPropertiesOnceAttached() throws BBjException, IllegalAccessException {
      ReflectionUtils.nullifyControl(component);
      component.setProperty("before", "value");
      ReflectionUtils.unNullifyControl(component, control);
      component.onAttach();
      component.setProperty("after", "value");
      component.setPropertyClientDefault("after", "value");
      ReflectionUtils.nullifyControl(component);

      verify(control, times(1)).setProperty("before", "value");
      verify(control, times(1)).setProperty("after", "value");
      assertNull(component.getProperty("before"));
      assertNull(component.getProperty("after"));
    }

    @Test
    void shouldSendThePropertyClientDefaultSetAfterAttach() throws BBjException {
      component.setPropertyClientDefault("theme", Theme.DEFAULT);

      component.setTheme(Theme.DEFAULT);

      verify(control, times(1)).setProperty("theme", "default");
    }

    @Test
    void shouldPassAnEnumAsItsJsonText() throws BBjException {
      component.setProperty("key", Expanse.MEDIUM);

      verify(control, times(1)).setProperty("key", "m");
      verify(control, times(0)).setProperty("key", Expanse.MEDIUM);
    }

    @Test
    void shouldPassAnEnumSetBeforeAttachAsItsJsonText()
        throws BBjException, IllegalAccessException {
      ReflectionUtils.nullifyControl(component);
      component.setProperty("key", Expanse.LARGE);
      assertEquals("l", component.getProperty("key"));

      ReflectionUtils.unNullifyControl(component, control);
      component.onAttach();

      verify(control, times(1)).setProperty("key", "l");
    }

    @Test
    void shouldPassAnEnumWithoutSerializedNameAsItsName() throws BBjException {
      component.setProperty("key", HasHighlightOnFocus.Behavior.FOCUS_OR_KEY);

      verify(control, times(1)).setProperty("key", "FOCUS_OR_KEY");
    }

    @Test
    void shouldPassOtherValuesAsTheyAre() throws BBjException {
      List<String> list = List.of("a", "b");
      Object object = new Object();

      component.setProperty("text", "value");
      component.setProperty("number", 10);
      component.setProperty("flag", true);
      component.setProperty("list", list);
      component.setProperty("object", object);
      component.setProperty("nothing", null);

      verify(control, times(1)).setProperty("text", "value");
      verify(control, times(1)).setProperty("number", 10);
      verify(control, times(1)).setProperty("flag", true);
      verify(control, times(1)).setProperty("list", list);
      verify(control, times(1)).setProperty("object", object);
      verify(control, times(1)).setProperty("nothing", null);
    }

    @Test
    void shouldPassAnEnumThatIsNotWrittenAsTextAsItIs() throws BBjException {
      component.setProperty("key", NumberedEnum.ONE);

      verify(control, times(1)).setProperty("key", NumberedEnum.ONE);
    }

    @Test
    void shouldPassAnEnumThatCannotBeWrittenAsJsonAsItIs() throws BBjException {
      doThrow(BBjException.class).when(control).setProperty("key", BrokenEnum.ONE);

      assertThrows(WebforjRuntimeException.class,
          () -> component.setProperty("key", BrokenEnum.ONE));
      verify(control, times(1)).setProperty("key", BrokenEnum.ONE);
    }

    @Test
    @DisplayName("Setting/getting properties when control is null")
    void settingGettingPropertiesWhenControlIsNull() throws IllegalAccessException, BBjException {
      ReflectionUtils.nullifyControl(component);

      component.setProperty("key", "value");

      assertEquals("value", component.getProperty("key"));

      verify(control, times(0)).setProperty("key", "value");
      verify(control, times(0)).getProperty("key");
    }

    @Test
    @DisplayName("Getting properties will respect the passed type")
    void gettingPropertiesWillRespectThePassedType() throws BBjException {
      doReturn("value").when(control).getProperty("key", String.class);

      component.setProperty("key", "value");
      assertEquals("value", component.getProperty("key", String.class));

      verify(control, times(1)).setProperty("key", "value");
      verify(control, times(1)).getProperty("key", String.class);
    }

    @Test
    @DisplayName("""
        Setting/getting properties when control throws
        BBjException a DwcjRuntimeException is thrown
        """)
    void settingGettingPropertiesWhenControlThrowsBbjException() throws BBjException {
      doThrow(BBjException.class).when(control).setProperty("key", "value");
      doThrow(BBjException.class).when(control).getProperty("key", Object.class);

      assertThrows(WebforjRuntimeException.class, () -> component.setProperty("key", "value"));
      assertThrows(WebforjRuntimeException.class, () -> component.getProperty("key"));
    }

    @Test
    @DisplayName("onAttach will re-apply properties changes")
    void onAttachWillReApplyingPropertiesChanges() throws BBjException, IllegalAccessException {
      ReflectionUtils.nullifyControl(component);
      component.setProperty("key-1", "value-1");
      component.setProperty("key-2", "value-2");

      ReflectionUtils.unNullifyControl(component, control);
      component.onAttach();

      verify(control, times(1)).setProperty("key-1", "value-1");
      verify(control, times(1)).setProperty("key-2", "value-2");
    }
  }

  @Nested
  @DisplayName("Text API")
  class TextApi {

    @Test
    @DisplayName("Setting/getting text when control is null")
    void settingGettingTextWhenControlIsNull() throws IllegalAccessException, BBjException {
      ReflectionUtils.nullifyControl(component);

      component.setText("value");
      assertEquals("value", component.getText());

      verify(control, times(0)).setText("value");
      verify(control, times(0)).getText();
    }

    @Test
    @DisplayName("Setting/getting text when control is not null")
    void settingGettingTextWhenControlIsNotNull() throws BBjException {
      doReturn("value").when(control).getText();

      component.setText("value");
      assertEquals("value", component.getText());

      verify(control, times(1)).setText("value");
      verify(control, times(1)).getText();
    }

    @Test
    void shouldPassMarkupRawSoControlRendersItLiterally() throws BBjException {
      String markup = "<b>hi</b> world";
      doReturn(markup).when(control).getText();

      component.setText(markup);
      assertEquals(markup, component.getText());

      verify(control, times(1)).setText(markup);
    }

    @Test
    void shouldRouteHtmlWrappedTextToHtmlSink() throws BBjException {
      component.setText("<html><b>hi</b></html>");

      verify(control, times(1)).setText("<html><b>hi</b></html>");
    }

    @Test
    void shouldPassHtmlWrappedTextThroughRawToHtmlSink() throws BBjException {
      component.setText("<html><b>hi</b><script>alert(1)</script></html>");

      verify(control, times(1)).setText("<html><b>hi</b><script>alert(1)</script></html>");
    }

    @ParameterizedTest
    @ValueSource(strings = {"<html><b>x</b></html>", "<html><html><b>x</b></html>",
        " <html><b>x</b></html>", "<HTML><b>x</b></HTML>", "<html> <html><b>x</b></html>"})
    void shouldSendPlainContentOfHtmlWrappedTextWhenLegacyDisabled(String text)
        throws BBjException {
      try (MockedStatic<Environment> mocked = mockStatic(Environment.class)) {
        Environment environment = mock(Environment.class);
        Config config = mock(Config.class);
        mocked.when(Environment::getCurrent).thenReturn(environment);
        when(environment.getConfig()).thenReturn(config);
        when(config.hasPath("webforj.legacyHtmlInText")).thenReturn(true);
        when(config.getIsNull("webforj.legacyHtmlInText")).thenReturn(false);
        when(config.getBoolean("webforj.legacyHtmlInText")).thenReturn(false);

        component.setText(text);
      }

      verify(control, times(1)).setText("<b>x</b>");
    }

    @Test
    @DisplayName("When value is null then empty string is returned")
    void whenValueIsNullThenEmptyStringIsReturned() throws IllegalAccessException {
      ReflectionUtils.nullifyControl(component);

      component.setText(null);
      assertSame("", component.getText());
    }

    @Test
    @DisplayName("""
        Setting/getting text when control throws
        BBjException a DwcjRuntimeException is thrown
        """)
    void settingGettingTextWhenControlThrowsBbjException() throws BBjException {
      doThrow(BBjException.class).when(control).setText(anyString());
      doThrow(BBjException.class).when(control).getText();

      assertThrows(WebforjRuntimeException.class, () -> component.setText("value"));
      assertThrows(WebforjRuntimeException.class, () -> component.getText());
    }

    @Test
    @DisplayName("catchup will re-apply text changes")
    void catchupWillReApplyingTextChanges() throws BBjException, IllegalAccessException {
      component.setText("value");

      ReflectionUtils.unNullifyControl(component, control);
      component.onAttach();

      verify(control, times(2)).setText("value");
    }

    @Test
    void shouldNotReApplyTextTheControlWasCreatedWith()
        throws BBjException, IllegalAccessException {
      ReflectionUtils.nullifyControl(component);
      component.setText("value");

      assertEquals("value", component.resolveControlText());
      ReflectionUtils.unNullifyControl(component, control);
      component.onAttach();

      verify(control, times(0)).setText("value");
    }

    @Test
    void shouldReApplyTextChangedAfterTheControlWasCreated()
        throws BBjException, IllegalAccessException {
      ReflectionUtils.nullifyControl(component);
      component.setText("created");

      component.resolveControlText();
      component.setText("changed");
      ReflectionUtils.unNullifyControl(component, control);
      component.onAttach();

      verify(control, times(1)).setText("changed");
    }

    @Test
    void shouldReApplyHtmlTextWhenTheControlWasCreatedWithItsPlainText()
        throws BBjException, IllegalAccessException {
      ReflectionUtils.nullifyControl(component);
      component.setHtml("<b>bold</b>");

      assertEquals("bold", component.resolveControlText());
      ReflectionUtils.unNullifyControl(component, control);
      component.onAttach();

      verify(control, times(1)).setText("<html><b>bold</b></html>");
    }

    @Test
    void shouldSetGetHtmlWhenControlNull() throws IllegalAccessException, BBjException {
      ReflectionUtils.nullifyControl(component);

      String html = "<p>hello</p>";
      String expected = "<html><p>hello</p></html>";

      component.setHtml(html);
      assertEquals(html, component.getHtml());

      verify(control, times(0)).setText(expected);
      verify(control, times(0)).getText();
    }

    @Test
    void shouldSetGetHtmlWhenControlNotNull() throws BBjException {
      String html = "<p>hello</p>";
      String expected = "<html><p>hello</p></html>";

      doReturn(expected).when(control).getText();

      component.setHtml(html);
      assertEquals(html, component.getHtml());

      verify(control, times(1)).setText(expected);
      verify(control, times(1)).getText();
    }

    @ParameterizedTest
    @ValueSource(strings = {"<HTML>x</HTML>", " <html>x</html>"})
    void shouldReturnContentOfHtmlWrappedValueFromGetHtml(String html) throws BBjException {
      doReturn(html).when(control).getText();

      assertEquals("x", component.getHtml());
    }
  }

  @Nested
  @DisplayName("HighlightOnFocus API")
  class HighlightOnFocusApi {

    @Test
    @DisplayName("Setting/getting highlightOnFocus when control is null")
    void settingGettingHighlightOnFocusWhenControlIsNull()
        throws IllegalAccessException, BBjException {
      ReflectionUtils.nullifyControl(component);

      component.setHighlightOnFocus(HasHighlightOnFocus.Behavior.ALL);
      assertSame(HasHighlightOnFocus.Behavior.ALL, component.getHighlightOnFocus());

      verify(control, times(0)).setHighlightOnFocus(HasHighlightOnFocus.Behavior.ALL.getValue());
      verify(control, times(0)).getHighlightOnFocus();
    }

    @Test
    @DisplayName("Setting/getting highlightOnFocus when control is not null")
    void settingGettingHighlightOnFocusWhenControlIsNotNull() throws BBjException {
      component.setHighlightOnFocus(HasHighlightOnFocus.Behavior.ALL);
      assertSame(HasHighlightOnFocus.Behavior.ALL, component.getHighlightOnFocus());

      verify(control, times(1)).setHighlightOnFocus(HasHighlightOnFocus.Behavior.ALL.getValue());
      verify(control, times(0)).getHighlightOnFocus();
    }

    @Test
    @DisplayName("onAttach will re-apply highlightOnFocus changes")
    void onAttachWillReApplyingHighlightOnFocusChanges()
        throws BBjException, IllegalAccessException {
      component.setHighlightOnFocus(HasHighlightOnFocus.Behavior.ALL);
      ReflectionUtils.unNullifyControl(component, control);
      component.onAttach();
      verify(control, times(2)).setHighlightOnFocus(HasHighlightOnFocus.Behavior.ALL.getValue());
    }
  }

  @Nested
  @DisplayName("Alignment API")
  class AlignmentApi {

    @Test
    @DisplayName("set/get alignment when control is null")
    void setGetAlignment() throws BBjException, IllegalAccessException {
      ReflectionUtils.nullifyControl(component);

      component.setHorizontalAlignment(DwcComponentMock.Alignment.RIGHT);
      assertEquals(DwcComponentMock.Alignment.RIGHT, component.getHorizontalAlignment());

      verify(control, times(0)).setAlignment(DwcComponentMock.Alignment.RIGHT.getValue());
      verify(control, times(0)).getAlignment();
    }

    @Test
    @DisplayName("set/get alignment when control is defined")
    void setGetAlignmentWhenControlIsDefined() throws BBjException {
      doReturn(DwcComponentMock.Alignment.RIGHT.getValue()).when(control).getAlignment();

      component.setHorizontalAlignment(DwcComponentMock.Alignment.RIGHT);
      assertEquals(DwcComponentMock.Alignment.RIGHT, component.getHorizontalAlignment());

      verify(control, times(1)).setAlignment(DwcComponentMock.Alignment.RIGHT.getValue());
      verify(control, times(1)).getAlignment();
    }

    @Test
    @DisplayName("""
        set/get alignment will re-throw a DwcjRuntimeException when a
        BBjException is thrown by the control
        """)
    void settingAlignmentWhenControlThrowsBbjException() throws BBjException {
      doThrow(BBjException.class).when(control).setAlignment(anyInt());
      doThrow(BBjException.class).when(control).getAlignment();

      assertThrows(WebforjRuntimeException.class,
          () -> component.setHorizontalAlignment(DwcComponentMock.Alignment.RIGHT));
      assertThrows(WebforjRuntimeException.class, () -> component.getHorizontalAlignment());
    }

    @Test
    @DisplayName("catchup will reapply alignment changes")
    void catchupWillReapplyAlignmentChanges() throws BBjException, IllegalAccessException {
      ReflectionUtils.nullifyControl(component);

      component.setHorizontalAlignment(DwcComponentMock.Alignment.RIGHT);
      assertEquals(DwcComponentMock.Alignment.RIGHT, component.getHorizontalAlignment());

      verify(control, times(0)).setAlignment(DwcComponentMock.Alignment.RIGHT.getValue());
      verify(control, times(0)).getAlignment();

      ReflectionUtils.unNullifyControl(component, control);
      component.onAttach();

      verify(control, times(1)).setAlignment(DwcComponentMock.Alignment.RIGHT.getValue());
      verify(control, times(0)).getAlignment();
    }

    @Test
    @DisplayName("catchup will skip alignment changes if it is the default alignment")
    void catchupWillSkipAlignmentChangesIfItIsTheDefaultAlignment()
        throws BBjException, IllegalAccessException {
      ReflectionUtils.nullifyControl(component);

      component.setDefaultHorizontalAlignment(DwcComponentMock.Alignment.RIGHT);
      component.setHorizontalAlignment(DwcComponentMock.Alignment.RIGHT);

      assertEquals(DwcComponentMock.Alignment.RIGHT, component.getHorizontalAlignment());

      verify(control, times(0)).setAlignment(DwcComponentMock.Alignment.RIGHT.getValue());
      verify(control, times(0)).getAlignment();

      ReflectionUtils.unNullifyControl(component, control);
      component.onAttach();

      verify(control, times(0)).setAlignment(DwcComponentMock.Alignment.RIGHT.getValue());
      verify(control, times(0)).getAlignment();
    }
  }

  @Test
  @DisplayName("A listener added before the attach is connected to the control on attach")
  void shouldConnectListenerAddedBeforeAttach() throws BBjException, IllegalAccessException {
    ReflectionUtils.nullifyControl(component);
    component.onMouseEnter(event -> {
    });
    ReflectionUtils.unNullifyControl(component, control);
    component.onAttach();

    verify(control, times(1)).setCallback(anyInt(), any(Object.class), eq("handleEvent"));
  }

  @Test
  @DisplayName("A listener added after the attach is connected to the control at once")
  void shouldConnectListenerAddedAfterAttach() throws BBjException {
    component.onAttach();
    component.onMouseEnter(event -> {
    });

    verify(control, times(1)).setCallback(anyInt(), any(Object.class), eq("handleEvent"));
  }

  @Test
  @DisplayName("Test mouse events")
  void testMouseEvents() {
    EventListener<MouseEnterEvent> mouseEnterListener = event -> {
    };
    EventListener<MouseExitEvent> mouseExitListener = event -> {
    };
    EventListener<RightMouseDownEvent> rightMouseDownListener = event -> {
    };

    ListenerRegistration<MouseEnterEvent> r1 = component.onMouseEnter(mouseEnterListener);
    ListenerRegistration<MouseExitEvent> r2 = component.onMouseExit(mouseExitListener);
    ListenerRegistration<RightMouseDownEvent> r3 =
        component.onRightMouseDown(rightMouseDownListener);

    assertEquals(1, component.getEventListeners(MouseEnterEvent.class).size());
    assertEquals(1, component.getEventListeners(MouseExitEvent.class).size());
    assertEquals(1, component.getEventListeners(RightMouseDownEvent.class).size());

    r1.remove();
    r2.remove();
    r3.remove();

    assertEquals(0, component.getEventListeners(MouseEnterEvent.class).size());
    assertEquals(0, component.getEventListeners(MouseExitEvent.class).size());
    assertEquals(0, component.getEventListeners(RightMouseDownEvent.class).size());
  }

  @Nested
  class StyleApi {

    @Test
    void shouldSetGetStyleWhenControlIsNull() throws IllegalAccessException, BBjException {
      ReflectionUtils.nullifyControl(component);

      component.setStyle("key", "value");
      assertSame("value", component.getStyle("key"));

      verify(control, times(0)).setStyle("key", "value");
      verify(control, times(0)).getStyle("key");
    }

    @Test
    void shouldSetGetStyleWhenControlIsNotNull() throws BBjException {
      doReturn("value").when(control).getStyle("key");

      component.setStyle("key", "value");
      assertSame("value", component.getStyle("key"));

      verify(control, times(1)).setStyle("key", "value");
      verify(control, times(1)).getStyle("key");
    }

    @Test
    void shouldNotKeepStylesOnceAttached() throws BBjException, IllegalAccessException {
      ReflectionUtils.nullifyControl(component);
      component.setStyle("before", "value");
      component.removeStyle("removed");
      ReflectionUtils.unNullifyControl(component, control);
      component.onAttach();
      component.setStyle("after", "value");
      component.removeStyle("before");
      ReflectionUtils.nullifyControl(component);

      verify(control, times(1)).setStyle("before", "value");
      verify(control, times(1)).unsetStyle("removed");
      verify(control, times(1)).setStyle("after", "value");
      verify(control, times(1)).unsetStyle("before");
      assertNull(component.getStyle("before"));
      assertNull(component.getStyle("after"));
    }

    @Test
    void shouldRemoveStyleWhenControlIsNull() throws IllegalAccessException, BBjException {
      ReflectionUtils.nullifyControl(component);

      component.setStyle("key", "value");
      assertSame("value", component.getStyle("key"));

      component.removeStyle("key");
      assertSame(null, component.getStyle("key"));

      verify(control, times(0)).unsetStyle("key");
    }

    @Test
    void shouldRemoveStyleWhenControlIsNotNull() throws BBjException {
      doReturn("value").when(control).getStyle("key");

      component.setStyle("key", "value");
      assertSame("value", component.getStyle("key"));

      component.removeStyle("key");
      verify(control, times(1)).unsetStyle("key");
    }

    @Test
    void shouldGetComputedStyleWhenControlNotNull() throws BBjException {
      doReturn("value").when(control).getComputedStyle("key");

      assertSame("value", component.getComputedStyle("key"));
      verify(control, times(1)).getComputedStyle("key");
    }

    @Test
    void shouldGetComputedStyleWhenControlNull() throws IllegalAccessException {
      ReflectionUtils.nullifyControl(component);

      component.setStyle("key", "value");
      assertSame("value", component.getComputedStyle("key"));
    }

    @Test
    void shouldCatchBbjException() throws BBjException {
      doThrow(BBjException.class).when(control).setStyle("key", "value");
      doThrow(BBjException.class).when(control).getStyle("key");
      doThrow(BBjException.class).when(control).unsetStyle("key");
      doThrow(BBjException.class).when(control).getComputedStyle("key");

      assertThrows(WebforjRuntimeException.class, () -> component.setStyle("key", "value"));
      assertThrows(WebforjRuntimeException.class, () -> component.getStyle("key"));
      assertThrows(WebforjRuntimeException.class, () -> component.removeStyle("key"));
      assertThrows(WebforjRuntimeException.class, () -> component.getComputedStyle("key"));
    }

    @Test
    void shouldReApplyingStyleChanges() throws BBjException, IllegalAccessException {
      component.setStyle("key1", "value1");
      component.setStyle("key2", "value2");
      component.removeStyle("key2");

      ReflectionUtils.unNullifyControl(component, control);
      component.onAttach();

      verify(control, times(2)).setStyle("key1", "value1");
    }
  }

  @Nested
  class SizeApi {

    @Test
    void shouldSetGetSize() throws IllegalAccessException {
      ReflectionUtils.nullifyControl(component);

      DwcComponentMock spy = spy(component);
      spy.setSize("100px", "200px");
      spy.setMinSize("50px", "100px");
      spy.setMaxSize("200px", "300px");

      assertEquals("100px", spy.getWidth());
      assertEquals("50px", spy.getMinWidth());
      assertEquals("200px", spy.getMaxWidth());
      assertEquals("200px", spy.getHeight());
      assertEquals("100px", spy.getMinHeight());
      assertEquals("300px", spy.getMaxHeight());

      verify(spy, times(1)).setStyle("width", "100px");
      verify(spy, times(1)).setStyle("min-width", "50px");
      verify(spy, times(1)).setStyle("max-width", "200px");
      verify(spy, times(1)).setStyle("height", "200px");
      verify(spy, times(1)).setStyle("min-height", "100px");
      verify(spy, times(1)).setStyle("max-height", "300px");

      spy.setSize(null, null);
      spy.setMinSize(null, null);
      spy.setMaxSize(null, null);

      assertNull(spy.getWidth());
      assertNull(spy.getMinWidth());
      assertNull(spy.getMaxWidth());
      assertNull(spy.getHeight());
      assertNull(spy.getMinHeight());
      assertNull(spy.getMaxHeight());

      verify(spy, times(1)).removeStyle("width");
      verify(spy, times(1)).removeStyle("min-width");
      verify(spy, times(1)).removeStyle("max-width");
      verify(spy, times(1)).removeStyle("height");
      verify(spy, times(1)).removeStyle("min-height");
      verify(spy, times(1)).removeStyle("max-height");
    }

    @Test
    void shouldGetComputedSize() throws IllegalAccessException {
      ReflectionUtils.nullifyControl(component);

      DwcComponentMock spy = spy(component);
      spy.setSize("100px", "200px");
      spy.setMinSize("50px", "100px");
      spy.setMaxSize("200px", "300px");

      assertEquals("100px", spy.getComputedWidth());
      assertEquals("50px", spy.getComputedMinWidth());
      assertEquals("200px", spy.getComputedMaxWidth());
      assertEquals("200px", spy.getComputedHeight());
      assertEquals("100px", spy.getComputedMinHeight());
      assertEquals("300px", spy.getComputedMaxHeight());
    }
  }

  @Nested
  class SlotsApi {

    @Test
    void shouldSetAndGetPrefix() {
      Component prefixComponent = mock(Component.class);
      component.setPrefixComponent(prefixComponent);
      assertEquals(prefixComponent, component.getPrefixComponent());
    }

    @Test
    void shouldDestroyExistingPrefixWhenSettingNull() {
      Component prefixComponent = mock(Component.class);
      component.setPrefixComponent(prefixComponent);
      assertEquals(prefixComponent, component.getPrefixComponent());

      component.setPrefixComponent(null);
      verify(prefixComponent, times(1)).destroy();
      assertNull(component.getPrefixComponent());
    }

    @Test
    void shouldSetAndGetSuffix() {
      Component suffixComponent = mock(Component.class);
      component.setSuffixComponent(suffixComponent);
      assertEquals(suffixComponent, component.getSuffixComponent());
    }

    @Test
    void shouldDestroyExistingSuffixWhenSettingNull() {
      Component suffixComponent = mock(Component.class);
      component.setSuffixComponent(suffixComponent);
      assertEquals(suffixComponent, component.getSuffixComponent());

      component.setSuffixComponent(null);
      verify(suffixComponent, times(1)).destroy();
      assertNull(component.getSuffixComponent());
    }

    @Test
    void shouldAttachPrefixAndSuffix() throws IllegalAccessException {
      SlotAssigner slotAssigner = mock(SlotAssigner.class);
      FieldUtils.writeField(component, "slotAssigner", slotAssigner, true);

      Component prefixComponent = mock(Component.class);
      Component suffixComponent = mock(Component.class);
      component.setPrefixComponent(prefixComponent);
      component.setSuffixComponent(suffixComponent);

      component.onAttach();

      verify(slotAssigner, times(1)).attach();
    }

    @Test
    void shouldNotCreateSlotAssignerOnAttach() throws IllegalAccessException {
      component.onAttach();

      assertNull(FieldUtils.readField(component, "slotAssigner", true));
    }

    @Test
    void shouldAttachSlotAssignerCreatedAfterAttach() {
      component.onAttach();

      assertTrue(component.getSlotAssigner().isAttached());
    }

    @Test
    void shouldNotAttachSlotAssignerCreatedBeforeAttach() {
      assertFalse(component.getSlotAssigner().isAttached());
    }

    @Test
    void shouldDestroyWithoutSlotAssigner() {
      assertDoesNotThrow(() -> component.destroy());
    }
  }

  @Nested
  @DisplayName("BbjId API")
  class BbjIdApi {

    @Test
    @DisplayName("Default Bbj ID is -1")
    void defaultBbjIdIsNegativeOne() throws IllegalAccessException {
      ReflectionUtils.nullifyControl(component);
      assertEquals(-1, component.getBBjId());
    }

    @Test
    @DisplayName("Setting and getting Bbj ID before attachment")
    void settingAndGettingBbjId() throws IllegalAccessException {
      ReflectionUtils.nullifyControl(component);
      component.setBBjId(100);
      assertEquals(100, component.getBBjId());
    }

    @Test
    @DisplayName("setBBjId throws IllegalStateException when already attached")
    void setBbjIdThrowsWhenAttached() {
      DwcComponentMock spied = spy(component);
      doReturn(true).when(spied).isAttached();
      assertThrows(IllegalStateException.class, () -> spied.setBBjId(100));
    }

    @Test
    @DisplayName("setBBjId throws IllegalArgumentException for negative ID")
    void setBbjIdThrowsForNegativeId() throws IllegalAccessException {
      ReflectionUtils.nullifyControl(component);
      assertThrows(IllegalArgumentException.class, () -> component.setBBjId(-1));
      assertThrows(IllegalArgumentException.class, () -> component.setBBjId(-100));
    }

    @Test
    @DisplayName("setBBjId accepts zero")
    void setBbjIdAcceptsZero() throws IllegalAccessException {
      ReflectionUtils.nullifyControl(component);
      component.setBBjId(0);
      assertEquals(0, component.getBBjId());
    }

    @Test
    @DisplayName("resolveControlId returns explicit ID when set")
    void resolveControlIdReturnsExplicitId() throws Exception {
      ReflectionUtils.nullifyControl(component);
      component.setBBjId(200);

      BBjWindow window = mock(BBjWindow.class);
      assertEquals(200, component.resolveControlId(window));
      verify(window, times(0)).getAvailableControlID();
    }

    @Test
    @DisplayName("resolveControlId falls back to window ID when not set")
    void resolveControlIdFallsBackToWindowId() throws Exception {
      ReflectionUtils.nullifyControl(component);

      BBjWindow window = mock(BBjWindow.class);
      when(window.getAvailableControlID()).thenReturn(999);

      assertEquals(999, component.resolveControlId(window));
      verify(window, times(1)).getAvailableControlID();
    }
  }

  @Nested
  class NameApi {

    @Test
    void shouldSetGetNameWhenControlIsNull() throws IllegalAccessException {
      ReflectionUtils.nullifyControl(component);
      component.setName("name");
      assertEquals("name", component.getName());
    }

    @Test
    void shouldSetGetNameWhenControlIsNotNull() throws BBjException {
      component.setName("name");
      assertEquals("name", component.getName());

      verify(control, times(1)).setName("name");
    }

    @Test
    void shouldReApplyingNameChanges() throws BBjException, IllegalAccessException {
      ReflectionUtils.nullifyControl(component);

      component.setName("name");
      assertEquals("name", component.getName());

      ReflectionUtils.unNullifyControl(component, control);
      component.onAttach();

      verify(control, times(1)).setName("name");
    }
  }

  // an enum with its own JSON rule: it is written as the number 1 and not as a text
  @JsonAdapter(NumberedEnumAdapter.class)
  enum NumberedEnum {
    ONE
  }

  static class NumberedEnumAdapter extends TypeAdapter<NumberedEnum> {
    @Override
    public void write(JsonWriter out, NumberedEnum value) throws IOException {
      out.value(1);
    }

    @Override
    public NumberedEnum read(JsonReader in) throws IOException {
      in.nextInt();
      return NumberedEnum.ONE;
    }
  }

  // an enum whose own JSON rule fails
  @JsonAdapter(BrokenEnumAdapter.class)
  enum BrokenEnum {
    ONE
  }

  static class BrokenEnumAdapter extends TypeAdapter<BrokenEnum> {
    @Override
    public void write(JsonWriter out, BrokenEnum value) throws IOException {
      throw new IllegalStateException("cannot be written");
    }

    @Override
    public BrokenEnum read(JsonReader in) throws IOException {
      throw new IllegalStateException("cannot be read");
    }
  }

  private static String jsonText(Enum<?> value) {
    return new Gson().toJsonTree(value).getAsString();
  }
}

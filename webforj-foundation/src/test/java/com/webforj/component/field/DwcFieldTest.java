package com.webforj.component.field;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;

import com.basis.bbj.proxies.sysgui.BBjEditBox;
import com.basis.startup.type.BBjException;
import com.webforj.component.Component;
import com.webforj.component.Expanse;
import com.webforj.component.ReflectionUtils;
import com.webforj.component.event.BlurEvent;
import com.webforj.component.event.KeypressEvent;
import com.webforj.component.event.ModifyEvent;
import com.webforj.data.concern.ValueChangeModeAware.ValueChangeMode;
import com.webforj.data.event.ValueChangeEvent;
import com.webforj.dispatcher.EventListener;
import com.webforj.dispatcher.ListenerRegistration;
import java.util.stream.Stream;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Nested;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.MethodSource;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.InjectMocks;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;

@ExtendWith(MockitoExtension.class)
class DwcFieldTest {

  @Mock
  BBjEditBox control;

  @InjectMocks
  DwcFieldMock component = new DwcFieldMock();

  @Nested
  class Constructs {

    @Test
    void shouldCreateFieldWithLabelValueAndPlaceholder() {
      component = new DwcFieldMock("label", "value", "placeholder");
      assertEquals("label", component.getLabel());
      assertEquals("value", component.getValue());
      assertEquals("placeholder", component.getPlaceholder());
      assertEquals(Expanse.MEDIUM, component.getExpanse());
    }

    @Test
    void shouldCreateFieldWithLabelValueAndListener() {
      EventListener<ValueChangeEvent<String>> listener = event -> {
      };
      component = new DwcFieldMock("label", "value", listener);
      assertEquals("label", component.getLabel());
      assertEquals("value", component.getValue());
      assertEquals("", component.getPlaceholder());
      assertEquals(Expanse.MEDIUM, component.getExpanse());
      assertEquals(1, component.getEventListeners(ValueChangeEvent.class).size());
    }

    @Test
    void shouldCreateFieldWithLabelAndValue() {
      component = new DwcFieldMock("label", "value");
      assertEquals("label", component.getLabel());
      assertEquals("value", component.getValue());
      assertEquals(Expanse.MEDIUM, component.getExpanse());
    }

    @Test
    void shouldCreateFieldWithLabelAndListener() {
      EventListener<ValueChangeEvent<String>> listener = event -> {
      };
      component = new DwcFieldMock("label", listener);
      assertEquals("label", component.getLabel());
      assertEquals(Expanse.MEDIUM, component.getExpanse());
      assertEquals(1, component.getEventListeners(ValueChangeEvent.class).size());
    }

    @Test
    void shouldCreateFieldWithListener() {
      EventListener<ValueChangeEvent<String>> listener = event -> {
      };
      component = new DwcFieldMock(listener);
      assertEquals(Expanse.MEDIUM, component.getExpanse());
      assertEquals(1, component.getEventListeners(ValueChangeEvent.class).size());
    }

    @Test
    void shouldCreateFieldWithLabel() {
      component = new DwcFieldMock("label");
      assertEquals("label", component.getLabel());
      assertEquals(Expanse.MEDIUM, component.getExpanse());
    }

    @Test
    void shouldCreateFieldWithDefaults() {
      assertEquals(Expanse.MEDIUM, component.getExpanse());
    }
  }

  @Test
  @DisplayName("Label")
  void label() throws IllegalAccessException {
    ReflectionUtils.nullifyControl(component);
    component.setLabel("label");
    assertEquals("label", component.getLabel());

    assertEquals("label", component.getProperty("label"));
  }

  @Test
  @DisplayName("Required")
  void required() throws BBjException {
    component.setRequired(true);
    assertEquals(true, component.isRequired());

    verify(control, times(1)).setProperty("required", true);
  }

  @Test
  @DisplayName("SpellCheck")
  void spellCheck() throws BBjException {
    component.setSpellCheck(true);
    assertEquals(true, component.isSpellCheck());

    verify(control, times(1)).setProperty("spellcheck", true);
  }

  @Nested
  @DisplayName("Focus API")
  class FocusApi {
    @Test
    @DisplayName("AutoFocus")
    void autoFocus() throws BBjException {
      component.setAutoFocus(true);
      assertEquals(true, component.isAutoFocus());

      verify(control, times(1)).setProperty("autofocus", true);
    }
  }

  @Nested
  @DisplayName("Events API")
  class EventsApi {

    @Test
    @DisplayName("adding/removing supported events")
    void addingRemovingSupportedEvents() {
      EventListener<ModifyEvent> modifyListener = event -> {
      };
      EventListener<KeypressEvent> keypressListener = event -> {
      };

      ListenerRegistration<ModifyEvent> r1 = component.onModify(modifyListener);
      ListenerRegistration<KeypressEvent> r2 = component.onKeypress(keypressListener);
      assertEquals(1, component.getEventListeners(ModifyEvent.class).size());
      assertEquals(1, component.getEventListeners(KeypressEvent.class).size());

      r1.remove();
      r2.remove();
      assertEquals(0, component.getEventListeners(ModifyEvent.class).size());
      assertEquals(0, component.getEventListeners(KeypressEvent.class).size());
    }

    @Test
    void shouldConfigureValueChangeEvent() {
      component.onValueChange(e -> {
      });
      assertEquals(1, component.getEventListeners(ModifyEvent.class).size());
      assertEquals(0, component.getEventListeners(BlurEvent.class).size());

      component.setValueChangeMode(ValueChangeMode.ON_BLUR);
      component.onValueChange(e -> {
      });
      assertEquals(1, component.getEventListeners(ModifyEvent.class).size());
      assertEquals(1, component.getEventListeners(BlurEvent.class).size());
    }
  }

  @Test
  void shouldSetGetHelperText() throws IllegalAccessException {
    ReflectionUtils.nullifyControl(component);

    component.setHelperText("helper text");
    assertEquals("helper text", component.getHelperText());

    assertEquals("helper text", component.getProperty("helperText"));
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
    void shouldSetAndGetSuffix() {
      Component suffixComponent = mock(Component.class);
      component.setSuffixComponent(suffixComponent);
      assertEquals(suffixComponent, component.getSuffixComponent());
    }
  }

  @Nested
  class ValidationOnLoad {

    @Test
    void shouldNotSendAutoValidateOnLoadWhenNeverRequired() throws IllegalAccessException {
      ReflectionUtils.nullifyControl(component);

      assertFalse(component.isAutoClientValidateOnLoad());
      assertNull(component.getProperty("autoValidateOnLoad"));
    }

    @ParameterizedTest
    @ValueSource(booleans = {true, false})
    void shouldFollowRequiredWhenOptionIsNotSet(boolean required) throws BBjException {
      component.setRequired(required);

      assertEquals(required, component.isAutoClientValidateOnLoad());
      verify(control, times(1)).setProperty("autoValidateOnLoad", required);
    }

    @Test
    void shouldTurnOffWhenRequiredIsRemoved() throws IllegalAccessException {
      ReflectionUtils.nullifyControl(component);

      component.setRequired(true);
      component.setRequired(false);

      assertFalse(component.isAutoClientValidateOnLoad());
      assertEquals(false, component.getProperty("autoValidateOnLoad"));
    }

    @ParameterizedTest
    @MethodSource("getExplicitOrders")
    void shouldKeepExplicitOptionInEitherOrder(boolean explicit, boolean required,
        boolean explicitFirst) throws IllegalAccessException {
      ReflectionUtils.nullifyControl(component);

      if (explicitFirst) {
        component.setAutoClientValidateOnLoad(explicit);
        component.setRequired(required);
      } else {
        component.setRequired(required);
        component.setAutoClientValidateOnLoad(explicit);
      }

      assertEquals(explicit, component.isAutoClientValidateOnLoad());
      assertEquals(explicit, component.getProperty("autoValidateOnLoad"));
    }

    private static Stream<Arguments> getExplicitOrders() {
      return Stream.of(Arguments.of(false, true, true), Arguments.of(false, true, false),
          Arguments.of(true, false, true), Arguments.of(true, false, false),
          Arguments.of(false, false, true), Arguments.of(false, false, false),
          Arguments.of(true, true, true), Arguments.of(true, true, false));
    }
  }
}

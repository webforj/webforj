package com.webforj.component.field;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyInt;
import static org.mockito.Mockito.clearInvocations;
import static org.mockito.Mockito.inOrder;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import com.basis.bbj.proxies.sysgui.BBjListSpinner;
import com.basis.startup.type.BBjException;
import com.basis.startup.type.BBjVector;
import java.util.Arrays;
import java.util.List;
import java.util.stream.Stream;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Nested;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.MethodSource;
import org.mockito.InOrder;

class HasOptionsMixinTest {
  BBjListSpinner spinner;
  HasOptionsMixin hasOptionsMixin;

  @BeforeEach
  void setUp() {
    spinner = mock(BBjListSpinner.class);
    hasOptionsMixin = spy(new HasOptionsMixin(mock(DwcField.class)));
    when(hasOptionsMixin.inferListSpinner()).thenReturn(spinner);
  }

  @Nested
  class OptionsListApi {

    @Test
    void shouldSetGetOptionsWhenControlIsNull() {
      when(hasOptionsMixin.inferListSpinner()).thenReturn(null);

      List<String> options = Arrays.asList("Option1", "Option2", "Option3");
      hasOptionsMixin.setOptions(options);
      assertEquals(options, hasOptionsMixin.getOptions());
    }

    @Test
    void shouldSetGetOptionsWhenControlIsNotNull() throws BBjException {
      List<String> options = Arrays.asList("Option1", "Option2", "Option3");
      hasOptionsMixin.setOptions(options);

      verify(spinner).setSpinList(any(BBjVector.class));
      assertEquals(options, hasOptionsMixin.getOptions());
    }
  }

  @Nested
  class OptionIndexApi {

    @Test
    void shouldSetGetOptionIndexWhenControlIsNull() {
      when(hasOptionsMixin.inferListSpinner()).thenReturn(null);

      List<String> options = Arrays.asList("Option1", "Option2", "Option3");
      hasOptionsMixin.setOptions(options);
      hasOptionsMixin.setOptionIndex(1);
      assertEquals(1, hasOptionsMixin.getOptionIndex());
    }

    @Test
    void shouldSetGetOptionIndexWhenControlIsNotNull() throws BBjException {
      List<String> options = Arrays.asList("Option1", "Option2", "Option3");
      hasOptionsMixin.setOptions(options);

      hasOptionsMixin.setOptionIndex(1);

      verify(spinner).setListIndex(1);
    }

    @Test
    void shouldWrapOptionIndexWhenControlIsNotNull() throws BBjException {
      List<String> options = Arrays.asList("zero", "one", "two");
      hasOptionsMixin.setOptions(options);

      hasOptionsMixin.setOptionIndex(5);

      verify(spinner).setListIndex(2);
    }

  }

  @Nested
  class OnAttach {
    private final List<String> options = List.of("PRJ001", "PRJ002", "PRJ003", "PRJ004");

    @ParameterizedTest
    @MethodSource("getMatchingTexts")
    void shouldSendIndexOfMatchingOption(String text, String mask, int expectedIndex)
        throws BBjException {
      DwcMaskedField<?, ?> field = createMaskedField(text, mask);
      HasOptionsMixin mixin = createMixin(field);

      mixin.onAttach();

      InOrder order = inOrder(spinner);
      order.verify(spinner).getText();
      order.verify(spinner).setSpinList(any(BBjVector.class));
      order.verify(spinner).setListIndex(expectedIndex);
      verify(field, never()).setText(any());
    }

    @Test
    void shouldSendIndexOfExactMatchWhenFieldHasNoMask() throws BBjException {
      DwcField<?, ?> field = mock(DwcField.class);
      when(spinner.getText()).thenReturn("PRJ003");
      HasOptionsMixin mixin = createMixin(field);

      mixin.onAttach();

      InOrder order = inOrder(spinner);
      order.verify(spinner).setSpinList(any(BBjVector.class));
      order.verify(spinner).setListIndex(2);
    }

    @Test
    void shouldSendTextAgainWhenNoOptionMatches() throws BBjException {
      DwcMaskedField<?, ?> field = createMaskedField("XYZ-999", "AAA-000");
      HasOptionsMixin mixin = createMixin(field);

      mixin.onAttach();

      InOrder order = inOrder(spinner);
      order.verify(spinner).setSpinList(any(BBjVector.class));
      order.verify(spinner).setText("XYZ-999");
      verify(spinner, never()).setListIndex(anyInt());
      verify(field, never()).setText(any());
    }

    @Test
    void shouldWriteRawHtmlTextBackUnchangedWhenNoOptionMatches() throws BBjException {
      String raw = "<html>&lt;html&gt;Draft&lt;/html&gt;</html>";
      DwcMaskedField<?, ?> field = createMaskedField(raw, "AAA-000");
      HasOptionsMixin mixin = createMixin(field);

      mixin.onAttach();

      InOrder order = inOrder(spinner);
      order.verify(spinner).setSpinList(any(BBjVector.class));
      order.verify(spinner).setText(raw);
      verify(spinner, never()).setListIndex(anyInt());
      verify(field, never()).setText(any());
    }

    @Test
    void shouldKeepExplicitIndexZeroWhenTextMatchesAnotherOption() throws BBjException {
      DwcMaskedField<?, ?> field = createMaskedField("PRJ002", "AAA-000");
      HasOptionsMixin mixin = createMixin(field);
      mixin.setOptionIndex(0);
      clearInvocations(spinner);

      mixin.onAttach();

      verify(spinner).setListIndex(0);
      verify(spinner, never()).setListIndex(1);
      verify(spinner, never()).getText();
      verify(spinner, never()).setText(any());
      verify(field, never()).setText(any());
    }

    @Test
    void shouldKeepSpinnerUntouchedWhenTextIsEmpty() throws BBjException {
      DwcMaskedField<?, ?> field = createMaskedField("", "AAA-000");
      HasOptionsMixin mixin = createMixin(field);

      mixin.onAttach();

      verify(spinner).setSpinList(any(BBjVector.class));
      verify(spinner, never()).setListIndex(anyInt());
      verify(field, never()).setText(any());
    }

    @Test
    void shouldKeepExplicitIndexWhenTextMatchesAnotherOption() throws BBjException {
      DwcMaskedField<?, ?> field = createMaskedField("PRJ-002", "AAA-000");
      HasOptionsMixin mixin = createMixin(field);
      mixin.setOptionIndex(2);
      clearInvocations(spinner);

      mixin.onAttach();

      verify(spinner).setListIndex(2);
      verify(spinner, never()).setListIndex(1);
      verify(field, never()).setText(any());
    }

    @Test
    void shouldKeepSpinnerUntouchedWhenOptionsAreEmpty() throws BBjException {
      DwcMaskedField<?, ?> field = createMaskedField("PRJ-002", "AAA-000");
      HasOptionsMixin mixin = spy(new HasOptionsMixin(field));
      when(mixin.inferListSpinner()).thenReturn(spinner);

      mixin.onAttach();

      verify(spinner, never()).setSpinList(any(BBjVector.class));
      verify(spinner, never()).setListIndex(anyInt());
      verify(field, never()).setText(any());
    }

    private static Stream<Arguments> getMatchingTexts() {
      return Stream.of(Arguments.of("PRJ002", "AAA-000", 1), Arguments.of("PRJ004", "AAA-000", 3),
          Arguments.of("PRJ003", "", 2));
    }

    private DwcMaskedField<?, ?> createMaskedField(String text, String mask) throws BBjException {
      DwcMaskedField<?, ?> field = mock(DwcMaskedField.class);
      when(spinner.getText()).thenReturn(text);
      when(field.getMask()).thenReturn(mask);

      return field;
    }

    private HasOptionsMixin createMixin(DwcField<?, ?> field) {
      HasOptionsMixin mixin = spy(new HasOptionsMixin(field));
      when(mixin.inferListSpinner()).thenReturn(null);
      mixin.setOptions(options);
      when(mixin.inferListSpinner()).thenReturn(spinner);

      return mixin;
    }
  }
}

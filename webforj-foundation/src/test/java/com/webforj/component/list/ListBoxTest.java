package com.webforj.component.list;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyInt;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.reset;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;

import com.basis.bbj.proxies.sysgui.BBjListBox;
import com.basis.startup.type.BBjException;
import com.basis.startup.type.BBjVector;
import com.webforj.component.ReflectionUtils;
import com.webforj.component.list.MultipleSelectableList.SelectionMode;
import com.webforj.data.binding.BindingContext;
import com.webforj.data.transformation.transformer.Transformer;
import com.webforj.exceptions.WebforjRuntimeException;
import java.util.Arrays;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Set;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Nested;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.EnumSource;
import org.mockito.InjectMocks;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;

@ExtendWith(MockitoExtension.class)
class ListBoxTest {

  @Mock
  BBjListBox control;

  @InjectMocks
  ListBox component = new ListBox();

  @Nested
  @DisplayName("SelectionMode API")
  class SelectionModeApi {

    @ParameterizedTest
    @EnumSource(SelectionMode.class)
    @DisplayName("should set/get SelectionMode")
    void shouldSetSelectionModeAndGetIt(SelectionMode mode) throws BBjException {
      component.setSelectionMode(mode);

      assertEquals(mode, component.getSelectionMode());
      verify(control, times(1)).setMultipleSelection(mode == SelectionMode.MULTIPLE);
    }

    @Test
    @DisplayName("should throw DwcjRuntimeException when BBjException is thrown")
    void shouldThrowDwcjRuntimeExceptionWhenBBjExceptionIsThrown() throws BBjException {
      doThrow(BBjException.class).when(control).setMultipleSelection(true);

      assertThrows(WebforjRuntimeException.class,
          () -> component.setSelectionMode(SelectionMode.MULTIPLE));
    }
  }

  @Nested
  @DisplayName("MultipleSelection API")
  class MultipleSelectionApi {

    @Test
    @DisplayName("should deselect item by key")
    void shouldDeselectItemByKey() throws BBjException {
      component.setSelectionMode(SelectionMode.MULTIPLE);
      component.add("key", "value");
      component.selectIndex(0);

      component.deselectKey("key");

      verify(control, times(1)).deselectIndex(0);
    }

    @Test
    @DisplayName("should deselect item by index")
    void shouldDeselectItemByIndex() throws BBjException {
      component.setSelectionMode(SelectionMode.MULTIPLE);
      component.add("key", "value");
      component.selectIndex(0);

      component.deselectIndex(0);

      verify(control, times(1)).deselectIndex(0);
    }

    @Test
    @DisplayName("should throw BBjException as DwcjRuntimeException")
    void shouldThrowBBjExceptionAsDwcjRuntimeExceptionWhenBBjExceptionIsThrown()
        throws BBjException {
      doThrow(BBjException.class).when(control).deselectIndex(0);
      component.setSelectionMode(SelectionMode.MULTIPLE);
      component.add("key", "value");
      component.selectIndex(0);

      assertThrows(WebforjRuntimeException.class, () -> component.deselectIndex(0));
    }

    @Test
    @DisplayName("should throw IllegalArgumentException when item not found during deselect")
    @SuppressWarnings("squid:S5778")
    void shouldThrowIllegalArgumentExceptionWhenItemNotFoundDuringDeselect() {
      component.setSelectionMode(SelectionMode.MULTIPLE);
      assertThrows(IllegalArgumentException.class,
          () -> component.deselect(new ListItem("key", "value")));
    }

    @Test
    @DisplayName("should deselect the first selected item when selection mode is single")
    void shouldDeselectTheFirstSelectedItemWhenSelectionModeIsSingle() throws BBjException {
      component.setSelectionMode(SelectionMode.SINGLE);
      component.add("key", "value");
      component.selectIndex(0);

      component.deselect();

      verify(control, times(1)).deselectIndex(0);

      reset(control);
      component.setSelectionMode(SelectionMode.MULTIPLE);
      component.selectIndex(0);
      component.deselect();

      verify(control, times(1)).deselectIndex(0);
    }

    @Test
    @DisplayName("should deselect all selected items")
    void shouldDeselectAllSelectedItems() throws BBjException {
      component.setSelectionMode(SelectionMode.MULTIPLE);
      component.add("key1", "value1");
      component.add("key2", "value2");
      component.add("key3", "value3");
      component.selectKey("key1", "key2", "key3");

      component.deselectAll();

      verify(control, times(1)).deselectAll();
    }

    @Test
    @DisplayName("should throw DwcjRuntimeException when deselectAll throws BBjException")
    void shouldThrowDwcjRuntimeExceptionWhenDeselectAllThrowsBBjException() throws Exception {
      component.setSelectionMode(SelectionMode.MULTIPLE);
      doThrow(BBjException.class).when(control).deselectAll();

      assertThrows(WebforjRuntimeException.class, () -> component.deselectAll());
    }

    @Test
    @DisplayName("should select items by keys")
    void shouldSelectItemsByKeys() throws BBjException {
      component.setSelectionMode(SelectionMode.MULTIPLE);
      component.add("key-1", "value-1");
      component.add("key-2", "value-2");
      component.add("key-3", "value-3");

      component.selectKey("key-2", "key-3");

      verify(control, times(1)).setSelectedIndices(new BBjVector(Arrays.asList(1, 2)));

      doReturn(new BBjVector(Arrays.asList(1, 2))).when(control).getSelectedIndices();

      assertEquals(2, component.getSelectedItems().size());
    }

    @Test
    @DisplayName("should select items by indices")
    void shouldSelectItemsByIndices() throws BBjException {
      component.setSelectionMode(SelectionMode.MULTIPLE);
      component.add("key-1", "value-1");
      component.add("key-2", "value-2");
      component.add("key-3", "value-3");

      component.selectIndex(1, 2);

      verify(control, times(1)).setSelectedIndices(new BBjVector(Arrays.asList(1, 2)));

      doReturn(new BBjVector(Arrays.asList(1, 2))).when(control).getSelectedIndices();

      assertEquals(2, component.getSelectedItems().size());
    }

    @Test
    @DisplayName("should throw DwcjRuntimeException when select throws BBjException")
    void shouldThrowDwcjRuntimeExceptionWhenSelectThrowsBBjException() throws BBjException {
      doThrow(BBjException.class).when(control)
          .setSelectedIndices(new BBjVector(Arrays.asList(1, 2)));
      component.setSelectionMode(SelectionMode.MULTIPLE);
      component.add("key-1", "value-1");
      component.add("key-2", "value-2");
      component.add("key-3", "value-3");

      assertThrows(WebforjRuntimeException.class, () -> component.selectKey("key-2", "key-3"));
    }

    @Test
    @DisplayName("should return selected indices when control is defined")
    void shouldReturnSelectedIndicesWhenControlIsDefined() throws BBjException {
      doReturn(new BBjVector(Arrays.asList(1, 2))).when(control).getSelectedIndices();

      component.setSelectionMode(SelectionMode.MULTIPLE);
      component.add("key-1", "value-1");
      component.add("key-2", "value-2");
      component.add("key-3", "value-3");

      assertEquals(2, component.getSelectedIndices().size());
      assertEquals(1, component.getSelectedIndices().get(0));
      assertEquals(2, component.getSelectedIndices().get(1));
    }

    @Test
    @DisplayName("should return selected indices when control is not defined")
    void shouldReturnSelectedIndicesWhenControlIsNotDefined() throws IllegalAccessException {
      ReflectionUtils.nullifyControl(component);

      component.setSelectionMode(SelectionMode.MULTIPLE);
      component.add("key-1", "value-1");
      component.add("key-2", "value-2");
      component.add("key-3", "value-3");

      assertEquals(0, component.getSelectedIndices().size());

      component.selectIndex(1, 2);

      assertEquals(2, component.getSelectedIndices().size());
      assertEquals(1, component.getSelectedIndices().get(0));
      assertEquals(2, component.getSelectedIndices().get(1));
    }

    @Test
    @DisplayName("should return selected keys")
    void shouldReturnSelectedKeys() throws IllegalAccessException {
      ReflectionUtils.nullifyControl(component);

      component.setSelectionMode(SelectionMode.MULTIPLE);
      component.add("key-1", "value-1");
      component.add("key-2", "value-2");
      component.add("key-3", "value-3");

      component.selectIndex(1, 2);

      assertEquals(2, component.getSelectedKeys().size());
      assertEquals("key-2", component.getSelectedKeys().get(0));
      assertEquals("key-3", component.getSelectedKeys().get(1));
    }

    @Test
    void shouldKeepEveryKeySelectedOneByOne() throws IllegalAccessException {
      ReflectionUtils.nullifyControl(component);

      component.setSelectionMode(SelectionMode.MULTIPLE);
      component.add("key-1", "value-1");
      component.add("key-2", "value-2");
      component.add("key-3", "value-3");

      component.selectKey("key-1");
      component.selectKey("key-3");
      component.selectKey("key-1");

      assertEquals(List.of("key-1", "key-3"), component.getSelectedKeys());
    }

    @Test
    void shouldAddEveryKeySelectedOneByOneToTheControl() throws BBjException {
      component.setSelectionMode(SelectionMode.MULTIPLE);
      component.add("key-1", "value-1");
      component.add("key-2", "value-2");
      component.add("key-3", "value-3");

      component.selectKey("key-1");
      component.selectKey("key-3");

      verify(control, times(1)).selectIndex(0);
      verify(control, times(1)).selectIndex(2);
      verify(control, times(0)).setSelectedIndices(any(BBjVector.class));
    }

    @Test
    void shouldThrowWebforjRuntimeExceptionWhenSelectingOneKeyFails() throws BBjException {
      doThrow(BBjException.class).when(control).selectIndex(0);
      component.setSelectionMode(SelectionMode.MULTIPLE);
      component.add("key-1", "value-1");

      assertThrows(WebforjRuntimeException.class, () -> component.selectKey("key-1"));
    }

    @Test
    @DisplayName("should throw DwcjRuntimeException when getSelectedIndices throws BBjException")
    void shouldThrowDwcjRuntimeExceptionWhenGetSelectedIndicesThrowsBBjException()
        throws BBjException {
      doThrow(BBjException.class).when(control).getSelectedIndices();
      assertThrows(WebforjRuntimeException.class, () -> component.getSelectedIndices());
    }
  }

  @Nested
  @DisplayName("Value API")
  class ValueApi {

    @Test
    void shouldClearSelectionWhenValueIsNull() throws IllegalAccessException {
      ReflectionUtils.nullifyControl(component);
      component.setSelectionMode(SelectionMode.MULTIPLE);
      component.add("key-1", "value-1");
      component.add("key-2", "value-2");
      component.setValue(List.of("key-1", "key-2"));
      assertEquals(List.of("key-1", "key-2"), component.getValue());

      component.setValue(null);

      assertEquals(List.of(), component.getValue());
    }

    @Test
    void shouldDeselectAllInControlWhenValueIsNull() throws BBjException {
      component.add("key-1", "value-1");
      component.setValue(List.of("key-1"));

      component.setValue(null);

      verify(control, times(1)).deselectAll();
    }
  }

  @Nested
  @DisplayName("Text API")
  class TextApi {

    @Test
    @DisplayName("should set text and get text")
    void shouldSetTextAndGetText() throws IllegalAccessException {
      ReflectionUtils.nullifyControl(component);

      component.setSelectionMode(SelectionMode.MULTIPLE);
      component.add("key-1", "value-1");
      component.add("key-2", "value-2");
      component.add("key-3", "value-3");

      component.setText("   value-2,    value-3");

      assertEquals("value-2,value-3", component.getText());
    }

    @Test
    @DisplayName("should return empty text when no items are selected")
    void shouldReturnEmptyTextWhenNoItemsAreSelected() throws IllegalAccessException {
      ReflectionUtils.nullifyControl(component);

      component.setSelectionMode(SelectionMode.MULTIPLE);
      component.add("key-1", "value-1");
      component.add("key-2", "value-2");
      component.add("key-3", "value-3");

      assertNull(component.getText());
    }

    @Test
    @DisplayName("should set text and get text in single selection mode")
    void shouldSetTextAndGetTextInSingleSelectionMode() throws IllegalAccessException {
      ReflectionUtils.nullifyControl(component);

      component.setSelectionMode(SelectionMode.SINGLE);
      component.add("key-1", "value-1");
      component.add("key-2", "value-2");
      component.add("key-3", "value-3");

      component.setText("   value-2,    value-3");

      assertEquals("value-2", component.getText());
    }
  }

  @Nested
  @DisplayName("OnAttach")
  class OnAttach {
    @Test
    @DisplayName("should re-apply items changes")
    void shouldReApplyItemsChanges() throws BBjException, IllegalAccessException {
      ReflectionUtils.nullifyControl(component);

      List<ListItem> items =
          List.of(new ListItem("key-1", "value-1"), new ListItem("key-2", "value-2"));
      component.insert(0, items);
      assertEquals(2, component.size());
      verify(control, times(0)).insertItems(anyInt(), any(BBjVector.class));

      ReflectionUtils.unNullifyControl(component, control);
      component.onAttach();

      assertEquals(2, component.size());
      verify(control, times(1)).insertItems(0,
          new BBjVector(items.stream().map(ListItem::getText).toList()));
    }

    @Test
    @DisplayName("should re-apply selection changes when selection mode is multiple")
    void shouldReApplySelectionChangesWhenSelectionModeIsMultiple()
        throws BBjException, IllegalAccessException {
      ReflectionUtils.nullifyControl(component);

      component.setSelectionMode(SelectionMode.MULTIPLE);
      component.add("key-1", "value-1");
      component.add("key-2", "value-2");
      component.add("key-3", "value-3");
      component.selectIndex(1, 2);

      assertEquals(2, component.getSelectedItems().size());
      assertEquals("key-2", component.getSelectedItems().get(0).getKey());
      assertEquals("key-3", component.getSelectedItems().get(1).getKey());

      ReflectionUtils.unNullifyControl(component, control);
      component.onAttach();

      verify(control, times(1)).setSelectedIndices(new BBjVector(Arrays.asList(1, 2)));
    }

    @Test
    void shouldReApplyEveryKeySelectedOneByOne() throws BBjException, IllegalAccessException {
      ReflectionUtils.nullifyControl(component);

      component.setSelectionMode(SelectionMode.MULTIPLE);
      component.add("key-1", "value-1");
      component.add("key-2", "value-2");
      component.add("key-3", "value-3");
      component.selectKey("key-1");
      component.selectKey("key-3");

      ReflectionUtils.unNullifyControl(component, control);
      component.onAttach();

      verify(control, times(1)).setSelectedIndices(new BBjVector(Arrays.asList(0, 2)));
    }

    @Test
    @DisplayName("should re-apply selection changes when selection mode is single")
    void shouldReApplySelectionChangesWhenSelectionModeIsSingle()
        throws BBjException, IllegalAccessException {
      ReflectionUtils.nullifyControl(component);

      component.add("key-1", "value-1");
      component.add("key-2", "value-2");
      component.selectIndex(1);

      assertEquals(component.getByIndex(1), component.getSelected());

      ReflectionUtils.unNullifyControl(component, control);
      component.onAttach();

      verify(control, times(1)).setSelectedIndices(new BBjVector(Arrays.asList(1)));
    }

    @Test
    @DisplayName("should re-apply selection mode changes")
    void shouldReApplySelectionModeChanges() throws BBjException, IllegalAccessException {
      ReflectionUtils.nullifyControl(component);

      component.setSelectionMode(SelectionMode.MULTIPLE);

      ReflectionUtils.unNullifyControl(component, control);
      component.onAttach();

      verify(control, times(1)).setMultipleSelection(true);
    }
  }

  @Nested
  class BindingApi {

    @Test
    void shouldBindSetPropertyToTheSelectedKeys() throws IllegalAccessException {
      ReflectionUtils.nullifyControl(component);
      component.setSelectionMode(SelectionMode.MULTIPLE);
      component.add("admin", "Admin");
      component.add("editor", "Editor");
      component.add("viewer", "Viewer");
      BindingContext<Account> context = new BindingContext<>(Account.class);
      context.bind(component, "roles").add();
      Account account = new Account();
      account.setRoles(Set.of("admin"));

      context.read(account);
      List<Object> readKeys = component.getSelectedKeys();
      component.selectKey("viewer");
      context.write(account);

      assertEquals(List.of("admin"), readKeys);
      assertEquals(new LinkedHashSet<>(List.of("admin", "viewer")), account.getRoles());
    }

    @Test
    void shouldReadNoSetAsNothingSelected() throws IllegalAccessException {
      ReflectionUtils.nullifyControl(component);
      component.add("admin", "Admin");
      BindingContext<Account> context = new BindingContext<>(Account.class);
      context.bind(component, "roles").add();
      component.selectKey("admin");

      context.read(new Account());

      assertEquals(List.of(), component.getSelectedKeys());
    }

    @Test
    void shouldKeepTransformerOfTheBinding() throws IllegalAccessException {
      ReflectionUtils.nullifyControl(component);
      component.add("admin", "Admin");
      BindingContext<Account> context = new BindingContext<>(Account.class);
      context.bind(component, "roles", Set.class)
          .useTransformer(Transformer.of(keys -> Set.of("custom"), roles -> List.of("admin")))
          .add();
      Account account = new Account();

      context.write(account);

      assertEquals(Set.of("custom"), account.getRoles());
    }

    @Test
    void shouldBindListPropertyToTheSelectedKeys() throws IllegalAccessException {
      ReflectionUtils.nullifyControl(component);
      component.add("admin", "Admin");
      BindingContext<Account> context = new BindingContext<>(Account.class);
      context.bind(component, "groups").add();
      Account account = new Account();

      component.selectKey("admin");
      context.write(account);

      assertEquals(List.of("admin"), account.getGroups());
    }
  }

  @Nested
  @DisplayName("Item text API")
  class ItemTextApi {

    @Test
    @DisplayName("should update the client when the text of an item changes")
    void shouldUpdateTheClientWhenTheTextOfAnItemChanges() throws BBjException {
      component.add("key-1", "value-1");
      component.add("key-2", "value-2");

      component.getByKey("key-2").setText("value-2-modified");

      verify(control, times(1)).setTextAt(1, "value-2-modified");
    }

    @Test
    @DisplayName("should throw WebforjRuntimeException when BBjException is thrown")
    void shouldThrowWebforjRuntimeExceptionWhenBBjExceptionIsThrown() throws BBjException {
      component.add("key", "value");
      doThrow(BBjException.class).when(control).setTextAt(0, "modified");

      ListItem item = component.getByKey("key");

      assertThrows(WebforjRuntimeException.class, () -> item.setText("modified"));
    }
  }

  public static class Account {
    private Set<String> roles;
    private List<String> groups;

    public Set<String> getRoles() {
      return roles;
    }

    public void setRoles(Set<String> roles) {
      this.roles = roles;
    }

    public List<String> getGroups() {
      return groups;
    }

    public void setGroups(List<String> groups) {
      this.groups = groups;
    }
  }
}

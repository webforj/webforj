package com.webforj.devtools.craftforj.utilities;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.when;

import com.basis.bbj.proxies.BBjSysGui;
import com.basis.bbj.proxies.sysgui.BBjTopLevelWindow;
import com.basis.startup.type.BBjException;
import com.basis.startup.type.BBjVector;
import com.webforj.Environment;
import com.webforj.component.Component;
import com.webforj.component.Composite;
import com.webforj.component.button.Button;
import com.webforj.component.icons.Icon;
import com.webforj.component.layout.flexlayout.FlexLayout;
import com.webforj.component.window.Frame;
import com.webforj.component.window.Window;
import java.util.ArrayList;
import java.util.List;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.mockito.MockedStatic;

@DisplayName("ComponentTree")
class ComponentTreeTest {

  static class Card extends Composite<FlexLayout> {
    private final Button action = new Button("Action");

    Card() {
      getBoundComponent().add(action);
    }
  }

  /**
   * Creates the top level windows of an application, one for each given owner.
   *
   * @param owners what each top level window holds as its user data
   * @return the mocked environment, to be closed by the test
   */
  static MockedStatic<Environment> createWindows(Object... owners) {
    try {
      List<BBjTopLevelWindow> windows = new ArrayList<>();
      for (Object owner : owners) {
        BBjTopLevelWindow window = mock(BBjTopLevelWindow.class);
        when(window.getUserData()).thenReturn(owner);
        windows.add(window);
      }

      BBjSysGui sysGui = mock(BBjSysGui.class);
      when(sysGui.getWindows()).thenReturn(new BBjVector(windows));
      Environment current = mock(Environment.class);
      when(current.getSysGui()).thenReturn(sysGui);

      MockedStatic<Environment> environment = mockStatic(Environment.class);
      environment.when(Environment::getCurrent).thenReturn(current);

      return environment;
    } catch (BBjException e) {
      throw new IllegalStateException(e);
    }
  }

  @Test
  @DisplayName("should find what a component holds, a parent before its children")
  void shouldFindBelow() {
    Button save = new Button("Save");
    Card card = new Card();
    FlexLayout row = new FlexLayout(save, card);
    FlexLayout layout = new FlexLayout(row);

    List<Component> below = ComponentTree.findBelow(layout);

    assertEquals(
        List.of("Element", "FlexLayout", "Element", "Button", "Card", "FlexLayout", "Element",
            "Button"),
        below.stream().map(component -> component.getClass().getSimpleName()).toList());
    assertSame(row, below.get(1));
    assertSame(save, below.get(3));
    assertSame(card, below.get(4));
    assertSame(card.action, below.get(7));
  }

  @Test
  @DisplayName("should find the prefix and the suffix a component was given")
  void shouldFindPrefixAndSuffix() {
    Icon star = new Icon("star", "tabler");
    Icon arrow = new Icon("arrow-right", "tabler");
    Button save = new Button("Save");
    save.setPrefixComponent(star);
    save.setSuffixComponent(arrow);
    FlexLayout layout = new FlexLayout(save);

    List<Component> below = ComponentTree.findBelow(layout);

    assertTrue(below.indexOf(save) < below.indexOf(star));
    assertTrue(below.indexOf(star) < below.indexOf(arrow));
  }

  @Test
  @DisplayName("should leave out a destroyed component and what it holds")
  void shouldLeaveOutDestroyedComponents() {
    Button kept = new Button("Kept");
    Button held = new Button("Held");
    FlexLayout destroyed = mock(FlexLayout.class);
    when(destroyed.isDestroyed()).thenReturn(true);
    when(destroyed.getComponents()).thenReturn(List.of(held));
    Frame frame = mock(Frame.class);
    when(frame.getComponents()).thenReturn(List.of(destroyed, kept));

    try (MockedStatic<Environment> environment = createWindows(frame)) {

      assertEquals(List.of(frame, kept), ComponentTree.findAll());
      assertTrue(ComponentLocator.findById(held.getComponentId()).isEmpty());
    }
  }

  @Test
  @DisplayName("should find the components of every frame and one of them by its id")
  void shouldFindAllAndById() {
    Button save = new Button("Save");
    FlexLayout layout = new FlexLayout(save);
    Frame frame = mock(Frame.class);
    when(frame.getComponents()).thenReturn(List.of(layout));

    try (MockedStatic<Environment> environment = createWindows(frame)) {

      List<Component> all = ComponentTree.findAll();

      assertEquals(4, all.size());
      assertSame(frame, all.get(0));
      assertSame(layout, all.get(1));
      assertSame(save, all.get(3));
      assertSame(save, ComponentLocator.findById(save.getComponentId()).orElseThrow());
      assertTrue(ComponentLocator.findById("missing").isEmpty());
      assertTrue(ComponentLocator.findById("").isEmpty());
      assertTrue(ComponentLocator.findById(null).isEmpty());
    }
  }

  @Test
  @DisplayName("should find every top level window, a frame or not, and leave out other windows")
  void shouldFindWindows() {
    Frame frame = mock(Frame.class);
    Window window = mock(Window.class);

    try (MockedStatic<Environment> environment = createWindows(frame, "not a window", window)) {
      assertEquals(List.of(frame, window), ComponentTree.findWindows());
    }
  }

  @Test
  @DisplayName("should find the components of a top level window that is not a frame")
  void shouldFindAllBelowWindow() {
    Button save = new Button("Save");
    Window window = mock(Window.class);
    when(window.getComponents()).thenReturn(List.of(save));

    try (MockedStatic<Environment> environment = createWindows(window)) {
      List<Component> all = ComponentTree.findAll();

      assertSame(window, all.get(0));
      assertSame(save, ComponentLocator.findById(save.getComponentId()).orElseThrow());
    }
  }
}

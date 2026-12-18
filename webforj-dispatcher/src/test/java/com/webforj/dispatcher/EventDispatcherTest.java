package com.webforj.dispatcher;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;

import java.util.ArrayList;
import java.util.EventObject;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.function.BiPredicate;
import java.util.function.Consumer;
import java.util.stream.Stream;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.MethodSource;

class EventDispatcherTest {

  private EventDispatcher dispatcher;

  @BeforeEach
  void setUp() {
    dispatcher = new EventDispatcher();
  }

  @Test
  void testAddListener() {
    EventListener<ClickEvent> listener = event -> {
    };
    ListenerRegistration<ClickEvent> registration =
        dispatcher.addListener(ClickEvent.class, listener);
    assertTrue(dispatcher.hasListener(ClickEvent.class, listener));
    assertEquals(1, dispatcher.getCount(ClickEvent.class));

    // Check ListenerRegistration methods
    assertNotNull(registration);
    assertEquals(ClickEvent.class, registration.getEventClass());
  }

  @Test
  void testRemoveListener() {
    EventListener<ClickEvent> listener = event -> {
    };
    ListenerRegistration<ClickEvent> registration =
        dispatcher.addListener(ClickEvent.class, listener);
    assertTrue(dispatcher.hasListener(ClickEvent.class, listener));

    // Remove the listener using ListenerRegistration
    registration.remove();
    assertFalse(dispatcher.hasListener(ClickEvent.class, listener));
  }

  @Test
  void testRemoveAllListenersOfType() {
    EventListener<ClickEvent> clickListener1 = event -> {
    };
    EventListener<ClickEvent> clickListener2 = event -> {
    };
    EventListener<MouseEvent> mouseEvent = event -> {
    };

    dispatcher.addListener(ClickEvent.class, clickListener1);
    dispatcher.addListener(ClickEvent.class, clickListener2);
    dispatcher.addListener(MouseEvent.class, mouseEvent);

    dispatcher.removeAllListeners(ClickEvent.class);

    assertFalse(dispatcher.hasListener(ClickEvent.class));
    assertTrue(dispatcher.hasListener(MouseEvent.class, mouseEvent));
  }

  @Test
  void testRemoveAllListeners() {
    EventListener<ClickEvent> clickListener1 = event -> {
    };
    EventListener<ClickEvent> clickListener2 = event -> {
    };
    EventListener<MouseEvent> mouseEvent = event -> {
    };

    dispatcher.addListener(ClickEvent.class, clickListener1);
    dispatcher.addListener(ClickEvent.class, clickListener2);
    dispatcher.addListener(MouseEvent.class, mouseEvent);

    dispatcher.removeAllListeners();

    assertFalse(dispatcher.hasListener(ClickEvent.class));
    assertFalse(dispatcher.hasListener(MouseEvent.class, mouseEvent));
  }

  @Test
  void testGetEventListeners() {
    EventListener<ClickEvent> clickListener1 = event -> {
    };
    EventListener<ClickEvent> clickListener2 = event -> {
    };
    EventListener<MouseEvent> mouseEvent = event -> {
    };

    dispatcher.addListener(ClickEvent.class, clickListener1);
    dispatcher.addListener(ClickEvent.class, clickListener2);
    dispatcher.addListener(MouseEvent.class, mouseEvent);

    assertEquals(2, dispatcher.getListeners(ClickEvent.class).size());
    assertEquals(1, dispatcher.getListeners(MouseEvent.class).size());
  }

  @Test
  void testDispatchEvent() {
    // Create a custom event and listener for testing
    ComponentMock component = new ComponentMock();
    Map<String, Object> eventMap = new HashMap<>() {
      {
        put("x", 50);
        put("y", 120);
      }
    };
    MouseEvent customMouseEvent = new MouseEvent(component, eventMap);

    // Create a listener that checks if the event data matches
    EventListener<MouseEvent> listener = event -> {
      assertSame(eventMap, event.getData());
    };

    dispatcher.addListener(MouseEvent.class, listener);
    dispatcher.dispatchEvent(customMouseEvent);
  }

  @Test
  void testDispatchEventWithFilter() {
    // Create mock components and events for testing
    ComponentMock component = new ComponentMock();
    Map<String, Object> eventMap = new HashMap<>();
    ClickEvent clickEvent = new ClickEvent(component, eventMap);

    // Create mock listeners
    EventListener<ClickEvent> clickListener1 = mock(EventListener.class);
    EventListener<ClickEvent> clickListener2 = mock(EventListener.class);
    EventListener<MouseEvent> mouseListener = mock(EventListener.class);

    // Add listeners to the dispatcher
    dispatcher.addListener(ClickEvent.class, clickListener1);
    dispatcher.addListener(ClickEvent.class, clickListener2);
    dispatcher.addListener(MouseEvent.class, mouseListener);

    // Define a filter that only allows the second click listener to be notified
    BiPredicate<EventListener<ClickEvent>, ClickEvent> filter =
        (listener, event) -> listener.equals(clickListener2);

    // Dispatch the click event with the filter
    dispatcher.dispatchEvent(clickEvent, filter);

    verify(clickListener1, times(0)).onEvent(any(ClickEvent.class));
    verify(mouseListener, times(0)).onEvent(any(MouseEvent.class));

    // Verify that the second click listener was called exactly once
    verify(clickListener2, times(1)).onEvent(clickEvent);
  }

  @Test
  void shouldCallListenersOfOneEventInTheOrderTheyWereAdded() {
    List<String> calls = new ArrayList<>();
    dispatcher.addListener(ClickEvent.class, (ClickEvent e) -> calls.add("first"));
    dispatcher.addListener(ClickEvent.class, (ClickEvent e) -> calls.add("second"));
    dispatcher.addListener(ClickEvent.class, (ClickEvent e) -> calls.add("third"));

    dispatcher.dispatchEvent(new ClickEvent(new ComponentMock(), new HashMap<>()));

    assertEquals(List.of("first", "second", "third"), calls);
    assertEquals(3, dispatcher.getCount(ClickEvent.class));
    assertEquals(3, dispatcher.getListeners(ClickEvent.class).size());
  }

  @Test
  void shouldKeepListenersOfSeveralEventTypesApart() {
    List<String> calls = new ArrayList<>();
    EventListener<ClickEvent> click = e -> calls.add("click");
    EventListener<MouseEvent> mouse = e -> calls.add("mouse");
    EventListener<KeyEvent> key = e -> calls.add("key");
    dispatcher.addListener(ClickEvent.class, click);
    dispatcher.addListener(MouseEvent.class, mouse);
    dispatcher.addListener(KeyEvent.class, key);

    dispatcher.dispatchEvent(new MouseEvent(new ComponentMock(), new HashMap<>()));
    dispatcher.dispatchEvent(new KeyEvent(new ComponentMock()));

    assertEquals(List.of("mouse", "key"), calls);
    assertTrue(dispatcher.hasListener(ClickEvent.class, click));
    assertTrue(dispatcher.hasListener(MouseEvent.class));
    assertEquals(1, dispatcher.getCount(KeyEvent.class));

    dispatcher.removeAllListeners(MouseEvent.class);
    assertFalse(dispatcher.hasListener(MouseEvent.class));
    assertEquals(0, dispatcher.getCount(MouseEvent.class));
    assertTrue(dispatcher.getListeners(MouseEvent.class).isEmpty());
    assertEquals(1, dispatcher.getCount(ClickEvent.class));
    assertEquals(1, dispatcher.getCount(KeyEvent.class));

    dispatcher.removeAllListeners(ClickEvent.class);
    assertFalse(dispatcher.hasListener(ClickEvent.class));
    assertEquals(1, dispatcher.getCount(KeyEvent.class));

    dispatcher.addListener(ClickEvent.class, click);
    dispatcher.addListener(MouseEvent.class, mouse);
    assertEquals(1, dispatcher.getCount(ClickEvent.class));
    assertEquals(1, dispatcher.getCount(MouseEvent.class));

    dispatcher.removeAllListeners();
    assertEquals(0, dispatcher.getCount(ClickEvent.class));
    assertEquals(0, dispatcher.getCount(MouseEvent.class));
    assertEquals(0, dispatcher.getCount(KeyEvent.class));
  }

  @Test
  void shouldRemoveOnlyTheGivenListener() {
    EventListener<ClickEvent> first = e -> {
    };
    EventListener<ClickEvent> second = e -> {
    };
    dispatcher.addListener(ClickEvent.class, first);
    dispatcher.removeListener(ClickEvent.class, second);
    assertEquals(1, dispatcher.getCount(ClickEvent.class));

    dispatcher.addListener(ClickEvent.class, second);
    dispatcher.removeListener(ClickEvent.class, first);

    assertFalse(dispatcher.hasListener(ClickEvent.class, first));
    assertTrue(dispatcher.hasListener(ClickEvent.class, second));
    assertEquals(List.of(second), dispatcher.getListeners(ClickEvent.class));

    dispatcher.removeListener(ClickEvent.class, second);
    assertFalse(dispatcher.hasListener(ClickEvent.class));
    assertTrue(dispatcher.getListeners(ClickEvent.class).isEmpty());
  }

  @Test
  void shouldKeepAListenerThatIsAddedTwice() {
    List<String> calls = new ArrayList<>();
    EventListener<ClickEvent> listener = e -> calls.add("call");
    dispatcher.addListener(ClickEvent.class, listener);
    dispatcher.addListener(ClickEvent.class, listener);

    dispatcher.dispatchEvent(new ClickEvent(new ComponentMock(), new HashMap<>()));
    assertEquals(2, calls.size());

    dispatcher.removeListener(ClickEvent.class, listener);
    assertEquals(1, dispatcher.getCount(ClickEvent.class));
  }

  @Test
  void shouldLetAListenerRemoveItselfWhileItIsCalled() {
    List<String> calls = new ArrayList<>();
    List<ListenerRegistration<ClickEvent>> registration = new ArrayList<>();
    registration.add(dispatcher.addListener(ClickEvent.class, (ClickEvent e) -> {
      calls.add("once");
      registration.get(0).remove();
    }));

    dispatcher.dispatchEvent(new ClickEvent(new ComponentMock(), new HashMap<>()));
    dispatcher.dispatchEvent(new ClickEvent(new ComponentMock(), new HashMap<>()));

    assertEquals(List.of("once"), calls);
    assertEquals(0, dispatcher.getCount(ClickEvent.class));
  }

  @Test
  void shouldNotCallAListenerAddedByTheOnlyListenerInTheSameDispatch() {
    List<String> calls = new ArrayList<>();
    dispatcher.addListener(ClickEvent.class, (ClickEvent e) -> {
      calls.add("first");
      dispatcher.addListener(ClickEvent.class, (ClickEvent inner) -> calls.add("added"));
    });

    dispatcher.dispatchEvent(new ClickEvent(new ComponentMock(), new HashMap<>()));

    assertEquals(List.of("first"), calls);
    assertEquals(2, dispatcher.getCount(ClickEvent.class));
  }

  @Test
  void shouldCallAListenerAddedByAnEarlierListenerInTheSameDispatch() {
    List<String> calls = new ArrayList<>();
    dispatcher.addListener(ClickEvent.class, (ClickEvent e) -> {
      calls.add("first");
      dispatcher.addListener(ClickEvent.class, (ClickEvent inner) -> calls.add("added"));
    });
    dispatcher.addListener(ClickEvent.class, (ClickEvent e) -> calls.add("second"));

    dispatcher.dispatchEvent(new ClickEvent(new ComponentMock(), new HashMap<>()));

    assertEquals(List.of("first", "second", "added"), calls);
  }

  @ParameterizedTest
  @MethodSource("callsWithANullEventClass")
  void shouldRejectANullEventClass(Consumer<EventDispatcher> call) {
    assertThrows(NullPointerException.class, () -> call.accept(dispatcher));
  }

  private static Stream<Consumer<EventDispatcher>> callsWithANullEventClass() {
    EventListener<EventObject> listener = e -> {
    };

    return Stream.of(d -> d.addListener(null, listener), d -> d.removeListener(null, listener),
        d -> d.removeAllListeners(null), d -> d.hasListener(null),
        d -> d.hasListener(null, listener), d -> d.getListeners(null), d -> d.getCount(null));
  }

  @Test
  void shouldNotBlockWhenOtherCodeHoldsTheMonitorOfTheDispatcher() throws Exception {
    EventListener<ClickEvent> listener = e -> {
    };
    Thread other;

    synchronized (dispatcher) {
      other = new Thread(() -> dispatcher.addListener(ClickEvent.class, listener));
      other.start();
      other.join();
    }

    assertTrue(dispatcher.hasListener(ClickEvent.class, listener));
  }

  @Test
  void shouldServeEventTypesAgainAfterTheirListenersWereRemoved() {
    List<String> calls = new ArrayList<>();
    EventListener<ClickEvent> click = e -> calls.add("click");
    EventListener<MouseEvent> mouse = e -> calls.add("mouse");
    EventListener<KeyEvent> key = e -> calls.add("key");

    for (int i = 0; i < 3; i++) {
      dispatcher.addListener(ClickEvent.class, click);
      dispatcher.addListener(MouseEvent.class, mouse);
      dispatcher.addListener(KeyEvent.class, key);
      dispatcher.removeListener(MouseEvent.class, mouse);
      dispatcher.dispatchEvent(new MouseEvent(new ComponentMock(), new HashMap<>()));
      dispatcher.dispatchEvent(new KeyEvent(new ComponentMock()));
      dispatcher.removeListener(KeyEvent.class, key);
      dispatcher.removeListener(ClickEvent.class, click);

      assertEquals(0, dispatcher.getCount(ClickEvent.class));
      assertEquals(0, dispatcher.getCount(MouseEvent.class));
      assertEquals(0, dispatcher.getCount(KeyEvent.class));
    }

    assertEquals(List.of("key", "key", "key"), calls);
  }

  @Test
  void shouldRemoveAListenerThatIsEqualToTheGivenOne() {
    EqualListener first = new EqualListener();
    dispatcher.addListener(ClickEvent.class, first);

    dispatcher.removeListener(ClickEvent.class, new EqualListener());
    assertEquals(0, dispatcher.getCount(ClickEvent.class));

    dispatcher.addListener(ClickEvent.class, first);
    dispatcher.addListener(ClickEvent.class, new EqualListener());
    assertTrue(dispatcher.hasListener(ClickEvent.class, new EqualListener()));
    dispatcher.removeListener(ClickEvent.class, new EqualListener());
    assertEquals(1, dispatcher.getCount(ClickEvent.class));
  }

  @Test
  void shouldReturnListenersThatCannotBeChanged() {
    EventListener<ClickEvent> listener = e -> {
    };
    dispatcher.addListener(ClickEvent.class, listener);
    List<EventListener<ClickEvent>> one = dispatcher.getListeners(ClickEvent.class);
    assertThrows(UnsupportedOperationException.class, () -> one.add(listener));

    dispatcher.addListener(ClickEvent.class, listener);
    List<EventListener<ClickEvent>> two = dispatcher.getListeners(ClickEvent.class);
    assertThrows(UnsupportedOperationException.class, () -> two.add(listener));
  }

  @Test
  void shouldRejectANullListener() {
    assertThrows(NullPointerException.class, () -> dispatcher.addListener(ClickEvent.class, null));
    assertEquals(0, dispatcher.getCount(ClickEvent.class));
    assertFalse(dispatcher.hasListener(ClickEvent.class, null));
  }

  private class EqualListener implements EventListener<ClickEvent> {
    @Override
    public void onEvent(ClickEvent event) {}

    @Override
    public boolean equals(Object other) {
      return other instanceof EqualListener;
    }

    @Override
    public int hashCode() {
      return 1;
    }
  }

  private class KeyEvent extends EventObject {
    public KeyEvent(Object source) {
      super(source);
    }
  }

  private class ComponentMock {
  }

  private class ClickEvent extends EventObject {

    @SuppressWarnings("unused")
    public ClickEvent(Object source, Map<String, Object> data) {
      super(source);
    }
  }

  private class MouseEvent extends EventObject {
    private final Map<String, Object> data;

    public MouseEvent(Object source, Map<String, Object> data) {
      super(source);
      this.data = data;
    }

    public Map<String, Object> getData() {
      return data;
    }
  }
}

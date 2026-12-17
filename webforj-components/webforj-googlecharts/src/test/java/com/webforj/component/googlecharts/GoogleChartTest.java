package com.webforj.component.googlecharts;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.atLeastOnce;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import com.webforj.component.element.Element;
import com.webforj.component.element.PropertyDescriptorTester;
import com.webforj.component.googlecharts.events.GoogleChartReadyEvent;
import com.webforj.component.googlecharts.events.GoogleChartSelectedEvent;
import com.webforj.dispatcher.EventListener;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Nested;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;

class GoogleChartTest {

  GoogleChart component;

  @BeforeEach
  void setUp() {
    component = new GoogleChart(GoogleChart.Type.PIE);
  }

  @Nested
  @DisplayName("Properties API")
  class PropertiesApi {

    @Test
    void shouldSetGetProperties() {
      assertDoesNotThrow(() -> {
        PropertyDescriptorTester.run(GoogleChart.class, component);
      });
    }
  }

  @Nested
  @DisplayName("Events API")
  class EventsApi {

    @Test
    void shouldAddOpenListener() {
      component.onSelect(event -> {
      });

      List<EventListener<GoogleChartSelectedEvent>> listeners =
          component.getEventListeners(GoogleChartSelectedEvent.class);

      assertEquals(1, listeners.size());
      assertTrue(listeners.get(0) instanceof EventListener<GoogleChartSelectedEvent>);
    }

    @Test
    void shouldAddCloseListener() {
      EventListener<GoogleChartReadyEvent> listener = event -> {
      };
      component.onReady(listener);

      List<EventListener<GoogleChartReadyEvent>> listeners =
          component.getEventListeners(GoogleChartReadyEvent.class);

      assertTrue(listeners.contains(listener));
    }
  }

  @Test
  void shouldReturnEmptyImageUriWhenNoDataAvailable() {
    String blank = "data:image/gif;base64,R0lGODlhAQABAAAAACH5BAEKAAEALAAAAAABAAEAAAICTAEAOw==";
    assertEquals(blank, component.getImageUri());
  }

  @Nested
  @DisplayName("Resize handling")
  class ResizeHandling {

    @Test
    void shouldObserveElementSizeOnFirstReadyEvent() {
      GoogleChart mock = spy(GoogleChart.class);
      Element element = mock(Element.class);
      when(mock.getOriginalElement()).thenReturn(element);

      mock.getEventListeners(GoogleChartReadyEvent.class)
          .forEach(listener -> listener.onEvent(new GoogleChartReadyEvent(mock, new HashMap<>())));

      ArgumentCaptor<String> scripts = ArgumentCaptor.forClass(String.class);
      verify(element, atLeastOnce()).executeJsAsync(scripts.capture());
      String script = String.join("\n", scripts.getAllValues());
      assertTrue(script.contains("new ResizeObserver"));
      assertTrue(script.contains("observe(component)"));
      assertTrue(script.contains("requestAnimationFrame"));
      assertFalse(script.contains("addEventListener('resize'"));
    }

    @Test
    void shouldDisconnectObserverBeforeElementIsDestroyed() {
      GoogleChart mock = spy(GoogleChart.class);
      Element real = mock.getOriginalElement();
      Element element = mock(Element.class);
      when(mock.getOriginalElement()).thenReturn(element);
      List<Boolean> destroyedDuringScript = new ArrayList<>();
      doAnswer(invocation -> {
        destroyedDuringScript.add(real.isDestroyed());
        return null;
      }).when(element).executeJsAsync(anyString());

      mock.destroy();

      ArgumentCaptor<String> scripts = ArgumentCaptor.forClass(String.class);
      verify(element).executeJsAsync(scripts.capture());
      assertTrue(scripts.getValue().contains("disconnect()"));
      assertFalse(scripts.getValue().contains("removeEventListener"));
      assertEquals(List.of(false), destroyedDuringScript);
    }

    @Test
    void shouldCancelPendingFrameWhenElementIsDestroyed() {
      GoogleChart mock = spy(GoogleChart.class);
      Element element = mock(Element.class);
      when(mock.getOriginalElement()).thenReturn(element);

      mock.destroy();

      ArgumentCaptor<String> scripts = ArgumentCaptor.forClass(String.class);
      verify(element).executeJsAsync(scripts.capture());
      assertTrue(scripts.getValue().contains("cancelAnimationFrame(component.___resizeFrame__)"));
      assertTrue(scripts.getValue().contains("component.___resizeFrame__ = null"));
    }

    @Test
    void shouldKeepPendingFrameOnElementAndCancelFrameOfReplacedObserver() {
      GoogleChart mock = spy(GoogleChart.class);
      Element element = mock(Element.class);
      when(mock.getOriginalElement()).thenReturn(element);

      mock.getEventListeners(GoogleChartReadyEvent.class)
          .forEach(listener -> listener.onEvent(new GoogleChartReadyEvent(mock, new HashMap<>())));

      ArgumentCaptor<String> scripts = ArgumentCaptor.forClass(String.class);
      verify(element, atLeastOnce()).executeJsAsync(scripts.capture());
      String script = String.join("\n", scripts.getAllValues());
      assertTrue(script.contains("component.___resizeFrame__ = requestAnimationFrame"));
      assertTrue(script.contains("component.___resizeFrame__ = null;\n"));
      assertTrue(script.contains("cancelAnimationFrame(component.___resizeFrame__)"));
    }

    @Test
    void shouldReadSizeInsideFrameAndStoreItOnlyWithRedraw() {
      GoogleChart mock = spy(GoogleChart.class);
      Element element = mock(Element.class);
      when(mock.getOriginalElement()).thenReturn(element);

      mock.getEventListeners(GoogleChartReadyEvent.class)
          .forEach(listener -> listener.onEvent(new GoogleChartReadyEvent(mock, new HashMap<>())));

      ArgumentCaptor<String> scripts = ArgumentCaptor.forClass(String.class);
      verify(element, atLeastOnce()).executeJsAsync(scripts.capture());
      String script = String.join("\n", scripts.getAllValues());
      assertTrue(script.contains("""
          component.___resizeFrame__ = requestAnimationFrame(() => {
                component.___resizeFrame__ = null;
                const frameSize = measure();
                if (frameSize.width <= 0 || frameSize.height <= 0
                    || (frameSize.width === last.width && frameSize.height === last.height)) {
                  return;
                }

                last = frameSize;
                component.redraw();
              });
          """.stripTrailing()));
      assertFalse(script.contains("last = size;"));
    }

    @Test
    void shouldMeasureContentBoxInSeedObserverAndFrame() {
      GoogleChart mock = spy(GoogleChart.class);
      Element element = mock(Element.class);
      when(mock.getOriginalElement()).thenReturn(element);

      mock.getEventListeners(GoogleChartReadyEvent.class)
          .forEach(listener -> listener.onEvent(new GoogleChartReadyEvent(mock, new HashMap<>())));

      ArgumentCaptor<String> scripts = ArgumentCaptor.forClass(String.class);
      verify(element, atLeastOnce()).executeJsAsync(scripts.capture());
      String script = String.join("\n", scripts.getAllValues());
      assertTrue(script.contains("""
          const measure = () => {
            const style = getComputedStyle(component);
            return {
              width: Math.round(component.clientWidth - (parseFloat(style.paddingLeft) || 0)
                  - (parseFloat(style.paddingRight) || 0)),
              height: Math.round(component.clientHeight - (parseFloat(style.paddingTop) || 0)
                  - (parseFloat(style.paddingBottom) || 0))
            };
          };

          let last = measure();
          component.___resizeObserver__ = new ResizeObserver(() => {
            const size = measure();
            if (size.width <= 0 || size.height <= 0
                || (size.width === last.width && size.height === last.height)) {
              return;
            }
          """));
      assertEquals(3, script.split("measure\\(\\)", -1).length - 1);
    }
  }
}

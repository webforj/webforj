package com.webforj.router;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotSame;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.atLeast;
import static org.mockito.Mockito.clearInvocations;
import static org.mockito.Mockito.inOrder;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import com.basis.bbj.proxies.BBjSysGui;
import com.basis.bbj.proxies.sysgui.BBjTopLevelWindow;
import com.basis.startup.type.BBjException;
import com.basis.startup.type.BBjVector;
import com.webforj.App;
import com.webforj.Environment;
import com.webforj.Page;
import com.webforj.ViewTransition;
import com.webforj.component.Component;
import com.webforj.component.element.ElementCompositeContainer;
import com.webforj.component.element.annotation.NodeName;
import com.webforj.component.window.Frame;
import com.webforj.component.window.Window;
import com.webforj.conceiver.ConceiverProvider;
import com.webforj.conceiver.DefaultConceiver;
import com.webforj.dispatcher.EventListener;
import com.webforj.i18n.LocaleObserver;
import com.webforj.i18n.LocaleObserverRegistry;
import com.webforj.i18n.TranslationResolver;
import com.webforj.i18n.event.LocaleEvent;
import com.webforj.router.annotation.FrameTitle;
import com.webforj.router.annotation.RouteTransition;
import com.webforj.router.concern.HasFrameTitle;
import com.webforj.router.event.ActivateEvent;
import com.webforj.router.event.DidEnterEvent;
import com.webforj.router.event.DidLeaveEvent;
import com.webforj.router.event.NavigateEvent;
import com.webforj.router.event.WillEnterEvent;
import com.webforj.router.event.WillLeaveEvent;
import com.webforj.router.exception.NotFoundException;
import com.webforj.router.history.History;
import com.webforj.router.history.Location;
import com.webforj.router.history.MemoryHistory;
import com.webforj.router.history.ParametersBag;
import com.webforj.router.observer.ActivateObserver;
import com.webforj.router.observer.DidEnterObserver;
import com.webforj.router.observer.DidLeaveObserver;
import com.webforj.router.observer.WillEnterObserver;
import com.webforj.router.observer.WillLeaveObserver;
import java.util.HashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Optional;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicReference;
import java.util.function.Consumer;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Nested;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.ArgumentCaptor;
import org.mockito.InOrder;
import org.mockito.MockedStatic;


class RouterTest {

  MockedStatic<ConceiverProvider> mockedConceiverProvider;
  History history;
  RouteRegistry registry;
  MockedStatic<Environment> mockedEnvironment;
  MockedStatic<Page> mockedPage;
  Router router;

  @BeforeEach
  void setUp() throws BBjException {
    mockedConceiverProvider = mockStatic(ConceiverProvider.class);
    when(ConceiverProvider.getCurrent()).thenReturn(new DefaultConceiver());

    history = new MemoryHistory();
    registry = new RouteRegistry();
    registry.register("/main", MainView.class);
    registry.register("/about", AboutView.class);
    registry.register("/main/:id", PageView.class, MainView.class);
    router = new Router(registry, history);

    mockedPage = mockStatic(Page.class);
    Page page = mock(Page.class);
    mockedPage.when(Page::getCurrent).thenReturn(page);

    mockedEnvironment = mockStatic(Environment.class);
    Environment environment = mock(Environment.class);
    mockedEnvironment.when(Environment::getCurrent).thenReturn(environment);
    BBjSysGui sysGui = mock(BBjSysGui.class);
    when(Environment.getCurrent().getSysGui()).thenReturn(sysGui);

    // Setup mock windows and their user data
    Frame f1 = mock(Frame.class);
    Frame f2 = mock(Frame.class);

    when(f1.getName()).thenReturn("frame1");
    when(f2.getName()).thenReturn("frame2");

    BBjTopLevelWindow w1 = mock(BBjTopLevelWindow.class);
    BBjTopLevelWindow w2 = mock(BBjTopLevelWindow.class);
    when(w1.getUserData()).thenReturn(f1);
    when(w2.getUserData()).thenReturn(f2);

    // Mock the windows returned by sysGui
    when(sysGui.getWindows()).thenReturn(new BBjVector(List.of(w1, w2)));
  }

  @AfterEach
  void teardown() {
    mockedEnvironment.close();
    mockedPage.close();
    mockedConceiverProvider.close();
  }

  @Nested
  class LocationNavigation {
    @Test
    @SuppressWarnings("squid:S5778")
    void shouldThrowExceptionWhenNavigateToInvalidLocation() {
      assertThrows(NotFoundException.class, () -> router.navigate(new Location("/invalidPath")));
    }

    @Test
    void shouldThrowWhenTheMatchedRouteHasNoComponent() {
      registry = spy(registry);
      when(registry.getComponentByRoute("/about")).thenReturn(Optional.empty());
      router = new Router(registry, history);
      Location location = new Location("/about");

      NotFoundException thrown =
          assertThrows(NotFoundException.class, () -> router.navigate(location));

      assertEquals("Path matched but no component found for location: /about", thrown.getMessage());
    }

    @Test
    void shouldLogTheNavigationWhenDebugIsOn() {
      router.setDebug(true);

      try (MockedStatic<RouterDevUtils> devUtils = mockStatic(RouterDevUtils.class)) {
        router.navigate(new Location("/about"));

        devUtils.verify(() -> RouterDevUtils.logNavigationAction(any(), eq(AboutView.class)));
      }
    }

    @Test
    void shouldNavigateToValidLocation() {
      AtomicBoolean onCompleteCalled = new AtomicBoolean(false);
      AtomicReference<Location> currentLocation = new AtomicReference<>();

      Location location = new Location("/main");
      Consumer<Optional<? extends Component>> onComplete = component -> {
        onCompleteCalled.set(true);
        currentLocation.set(history.getLocation().orElse(null));
      };

      router.navigate(location, onComplete);

      assertTrue(onCompleteCalled.get());
      assertEquals("/main", currentLocation.get().getFullURI());
    }

    @Test
    void shouldNavigateToLocationWithOptionsAndCallback() {
      AtomicBoolean onCompleteCalled = new AtomicBoolean(false);
      NavigationOptions options = new NavigationOptions();
      Consumer<Optional<? extends Component>> onComplete = component -> onCompleteCalled.set(true);

      Location location = new Location("/main");
      router.navigate(location, options, onComplete);

      assertTrue(onCompleteCalled.get());
      assertEquals("/main", history.getLocation().orElseThrow().getFullURI());
    }

    @Test
    void shouldNavigateToLocationWithOptionsOnly() {
      NavigationOptions options = new NavigationOptions();

      Location location = new Location("/main");
      router.navigate(location, options);

      assertEquals("/main", history.getLocation().orElseThrow().getFullURI());
    }

    @Test
    void shouldNavigateToLocationWithCallbackOnly() {
      AtomicBoolean onCompleteCalled = new AtomicBoolean(false);
      Consumer<Optional<? extends Component>> onComplete = component -> onCompleteCalled.set(true);

      Location location = new Location("/main");
      router.navigate(location, onComplete);

      assertTrue(onCompleteCalled.get());
      assertEquals("/main", history.getLocation().orElseThrow().getFullURI());
    }

    @Test
    void shouldNavigateToLocationWithoutAdditionalOptions() {
      Location location = new Location("/main");
      router.navigate(location);

      assertEquals("/main", history.getLocation().orElseThrow().getFullURI());
    }

    @Test
    void shouldDispatchTheNavigatedEventWithTheLocationAsStringLiteral() {
      Page page = Page.getCurrent();
      ArgumentCaptor<String> script = ArgumentCaptor.forClass(String.class);

      router.navigate(new Location("/about?q=it's);#a'("));

      verify(page).executeJsVoidAsync(script.capture());
      assertEquals("""
          const navigateEvent = new CustomEvent('dwc-navigated', \
          {detail:"/about?q\\u003dit\\u0027s);#a\\u0027("});
          window.dispatchEvent(navigateEvent);
          """, script.getValue());
    }
  }

  @Nested
  class ComponentNavigation {
    @Test
    void shouldNavigateToComponentWithParamsAndOptionsAndCallback() {
      AtomicBoolean onCompleteCalled = new AtomicBoolean(false);
      ParametersBag params = new ParametersBag();
      params.put("id", "123");


      NavigationOptions options = new NavigationOptions();
      Consumer<Optional<PageView>> onComplete = component -> onCompleteCalled.set(true);

      router.navigate(PageView.class, options, params, onComplete);

      assertTrue(onCompleteCalled.get());
      assertEquals("/main/123", history.getLocation().orElseThrow().getFullURI());
    }

    @Test
    void shouldNavigateToComponentWithParamsAndOptions() {
      ParametersBag params = new ParametersBag();
      params.put("id", "123");

      NavigationOptions options = new NavigationOptions();

      router.navigate(PageView.class, options, params);

      assertEquals("/main/123", history.getLocation().orElseThrow().getFullURI());
    }

    @Test
    void shouldNavigateToComponentWithParamsAndCallback() {
      AtomicBoolean onCompleteCalled = new AtomicBoolean(false);
      ParametersBag params = new ParametersBag();
      params.put("id", "123");

      Consumer<Optional<PageView>> onComplete = component -> onCompleteCalled.set(true);

      router.navigate(PageView.class, params, onComplete);

      assertTrue(onCompleteCalled.get());
      assertEquals("/main/123", history.getLocation().orElseThrow().getFullURI());
    }

    @Test
    void shouldNavigateToComponentWithParamsOnly() {
      ParametersBag params = new ParametersBag();
      params.put("id", "123");

      router.navigate(PageView.class, params);

      assertEquals("/main/123", history.getLocation().orElseThrow().getFullURI());
    }

    @Test
    void shouldNavigateToComponentWithOptionsAndCallback() {
      AtomicBoolean onCompleteCalled = new AtomicBoolean(false);
      NavigationOptions options = new NavigationOptions();
      Consumer<Optional<MainView>> onComplete = component -> onCompleteCalled.set(true);

      router.navigate(MainView.class, options, onComplete);

      assertTrue(onCompleteCalled.get());
      assertEquals("/main", history.getLocation().orElseThrow().getFullURI());
    }

    @Test
    void shouldNavigateToComponentWithOptionsOnly() {
      NavigationOptions options = new NavigationOptions();

      router.navigate(MainView.class, options);

      assertEquals("/main", history.getLocation().orElseThrow().getFullURI());
    }

    @Test
    void shouldNavigateToComponentWithCallbackOnly() {
      AtomicBoolean onCompleteCalled = new AtomicBoolean(false);
      Consumer<Optional<MainView>> onComplete = component -> onCompleteCalled.set(true);

      router.navigate(MainView.class, onComplete);

      assertTrue(onCompleteCalled.get());
      assertEquals("/main", history.getLocation().orElseThrow().getFullURI());
    }

    @Test
    void shouldNavigateToComponentWithoutAdditionalOptions() {
      router.navigate(MainView.class);

      assertEquals("/main", history.getLocation().orElseThrow().getFullURI());
    }
  }

  @Nested
  class Events {
    @Test
    void shouldHandleEnterListeners() {
      EventListener<WillEnterEvent> willEnterListener = mock(EventListener.class);
      EventListener<DidEnterEvent> didEnterListener = mock(EventListener.class);
      router.onWillEnter(willEnterListener);
      router.onDidEnter(didEnterListener);

      Location location = new Location("/main");
      Consumer<Optional<? extends Component>> onComplete = component -> {
        verify(willEnterListener, atLeast(1)).onEvent(any(WillEnterEvent.class));
        verify(didEnterListener, atLeast(1)).onEvent(any(DidEnterEvent.class));
      };

      router.navigate(location, onComplete);
    }

    @Test
    void shouldHandleLeaveListeners() {
      router.navigate(new Location("/about"), c -> {
        EventListener<WillLeaveEvent> willLeaveListener = mock(EventListener.class);
        EventListener<DidLeaveEvent> didLeaveListener = mock(EventListener.class);
        router.onWillLeave(willLeaveListener);
        router.onDidLeave(didLeaveListener);

        Location location = new Location("/main");
        Consumer<Optional<? extends Component>> onComplete = component -> {
          verify(willLeaveListener, atLeast(1)).onEvent(any(WillLeaveEvent.class));
          verify(didLeaveListener, atLeast(1)).onEvent(any(DidLeaveEvent.class));
        };

        router.navigate(location, onComplete);
      });
    }

    @Test
    void shouldHandleActivateListeners() {
      EventListener<ActivateEvent> activateListener = mock(EventListener.class);
      router.onActivate(activateListener);

      Location location = new Location("/main");
      Consumer<Optional<? extends Component>> onComplete = component -> {
        // navigate now again to /main/123
        router.navigate(new Location("/main/123"), c -> {
          verify(activateListener, atLeast(1)).onEvent(any(ActivateEvent.class));
        });
      };

      router.navigate(location, onComplete);
    }

    @Test
    void shouldHandleNavigateListeners() {
      EventListener<NavigateEvent> didNavigateListener = mock(EventListener.class);
      router.onNavigate(didNavigateListener);


      Location location = new Location("/main");
      Consumer<Optional<? extends Component>> onComplete = component -> {
        verify(didNavigateListener, atLeast(1)).onEvent(any(NavigateEvent.class));
      };

      router.navigate(location, onComplete);
    }
  }

  @Nested
  class Observers {
    @Test
    void shouldHandleObservers() {
      AtomicReference<PageView> pageViewRef = new AtomicReference<>();
      router.navigate(new Location("/main/123"), c -> {
        PageView pageView = (PageView) c.get();
        pageViewRef.set(pageView);

        assertTrue(pageView.onWillEnterInvoked);
        assertTrue(pageView.onDidEnterInvoked);
        assertFalse(pageViewRef.get().onActivateInvoked);
      });

      router.navigate(new Location("/main/123"), c -> {
        assertTrue(pageViewRef.get().onActivateInvoked);
      });

      router.navigate(new Location("/main"), c -> {
        assertTrue(pageViewRef.get().onWillLeaveInvoked);
        assertTrue(pageViewRef.get().onDidLeaveInvoked);
      });
    }
  }

  @Nested
  class NavigationOptionsBehavior {
    @BeforeEach
    void setup() {
      history = spy(history);
      router = new Router(registry, history);
    }

    @Test
    void shouldPushToHistoryWhenNavigationTypeIsPush() {
      NavigationOptions options =
          new NavigationOptions().setNavigationType(NavigationOptions.NavigationType.PUSH);

      router.navigate(new Location("/main"), options);

      assertEquals("/main", history.getLocation().orElseThrow().getFullURI());
      verify(history).pushState(any(), any());
    }

    @Test
    void shouldReplaceHistoryWhenNavigationTypeIsReplace() {
      NavigationOptions options =
          new NavigationOptions().setNavigationType(NavigationOptions.NavigationType.REPLACE);

      router.navigate(new Location("/main"), options);
      assertEquals("/main", history.getLocation().orElseThrow().getFullURI());
      verify(history).replaceState(any(), any());
    }

    @Test
    void shouldNotFireEventsWhenFireEventsIsFalse() {
      AtomicBoolean willEnterEventFired = new AtomicBoolean(false);
      AtomicBoolean didEnterEventFired = new AtomicBoolean(false);
      AtomicBoolean didNavigateEventFired = new AtomicBoolean(false);
      AtomicBoolean willLeaveEventFired = new AtomicBoolean(false);
      AtomicBoolean didLeaveEventFired = new AtomicBoolean(false);

      router.onWillEnter(event -> willEnterEventFired.set(true));
      router.onDidEnter(event -> didEnterEventFired.set(true));
      router.onNavigate(event -> didNavigateEventFired.set(true));
      router.onWillLeave(event -> willLeaveEventFired.set(true));
      router.onDidLeave(event -> didLeaveEventFired.set(true));

      NavigationOptions options = new NavigationOptions().setFireEvents(false);

      router.navigate(new Location("/main"), options);

      assertFalse(willEnterEventFired.get());
      assertFalse(didEnterEventFired.get());
      assertFalse(didNavigateEventFired.get());

      assertFalse(didLeaveEventFired.get());
    }

    @Test
    void shouldNotInvokeObserversWhenInvokeObserversIsFalse() {
      NavigationOptions options = new NavigationOptions().setInvokeObservers(false);

      ParametersBag params = new ParametersBag();
      params.put("id", "123");

      router.navigate(PageView.class, options, params, c -> {
        PageView pageView = (PageView) c.get();
        assertFalse(pageView.onWillEnterInvoked);
        assertFalse(pageView.onDidEnterInvoked);
        assertFalse(pageView.onWillLeaveInvoked);
        assertFalse(pageView.onDidLeaveInvoked);
      });
    }

    @Test
    void shouldNotUpdateHistoryWhenUpdateHistoryIsFalse() {
      NavigationOptions options = new NavigationOptions().setUpdateHistory(false);

      router.navigate(new Location("/about"));
      router.navigate(new Location("/main"), options);

      assertEquals("/about", history.getLocation().orElseThrow().getFullURI());
    }

    // https://github.com/webforj/webforj/issues/1282
    @Test
    void shouldUpdateResolvedLocationAfterBackNavigation() {
      // Navigate to list
      router.navigate(new Location("/main"));
      assertEquals("/main", router.getResolvedLocation().orElseThrow().getFullURI());

      // Navigate to details
      router.navigate(new Location("/main/1"));
      assertEquals("/main/1", router.getResolvedLocation().orElseThrow().getFullURI());

      // Simulate history.back(), router re-navigates with updateHistory=false
      NavigationOptions backOptions = new NavigationOptions().setUpdateHistory(false);
      router.navigate(new Location("/main"), backOptions);

      // Resolved location must be updated even though history was not written
      assertEquals("/main", router.getResolvedLocation().orElseThrow().getFullURI());
    }

    @Test
    void shouldPassStateObjectToHistory() {
      Object state = new Object();
      NavigationOptions options = new NavigationOptions().setState(state)
          .setNavigationType(NavigationOptions.NavigationType.PUSH);

      router.navigate(new Location("/main"), options);

      verify(history).pushState(eq(state), any());
    }
  }

  @Nested
  class RouteRetrieval {

    @Test
    void shouldReturnRoutePatternForValidLocation() {
      Location location = new Location("/main");
      Optional<RoutePattern> routePattern = router.getRoutePatternByLocation(location);
      assertTrue(routePattern.isPresent());
      assertEquals("/main", routePattern.get().getPattern());
    }

    @Test
    void shouldReturnEmptyOptionalForInvalidLocation() {
      Location location = new Location("/invalidPath");
      Optional<RoutePattern> routePattern = router.getRoutePatternByLocation(location);
      assertFalse(routePattern.isPresent());
    }

    @Test
    void shouldReturnLocationForComponentWithParams() {
      ParametersBag params = new ParametersBag();
      params.put("id", "123");

      Optional<Location> location = router.getLocation(PageView.class, params);
      assertTrue(location.isPresent());
      assertEquals("/main/123", location.get().getFullURI());
    }

    @Test
    void shouldReturnLocationForComponentWithoutParams() {
      Optional<Location> location = router.getLocation(MainView.class);
      assertTrue(location.isPresent());
      assertEquals("/main", location.get().getFullURI());
    }

    @Test
    void shouldReturnEmptyOptionalForComponentWithoutRoute() {
      Optional<Location> location = router.getLocation(NonRegisteredView.class);
      assertFalse(location.isPresent());
    }

    @Test
    void shouldReturnUriForComponentWithParams() {
      ParametersBag params = new ParametersBag();
      params.put("id", "123");

      Optional<String> uri = router.getUri(PageView.class, params);
      assertTrue(uri.isPresent());
      assertEquals("/main/123", uri.get());
    }

    @Test
    void shouldReturnUriForComponentWithoutParams() {
      Optional<String> uri = router.getUri(MainView.class);
      assertTrue(uri.isPresent());
      assertEquals("/main", uri.get());
    }

    @Test
    void shouldReturnEmptyOptionalForComponentWithoutRouteUri() {
      Optional<String> uri = router.getUri(NonRegisteredView.class);
      assertFalse(uri.isPresent());
    }

    @Test
    void shouldReturnLastResolvedLocation() {
      Location location = new Location("/main");
      router.navigate(location);
      Optional<Location> resolvedLocation = router.getResolvedLocation();
      assertTrue(resolvedLocation.isPresent());
      assertEquals("/main", resolvedLocation.get().getFullURI());
    }

    @Test
    void shouldReturnEmptyOptionalWhenNoResolvedLocation() {
      Optional<Location> resolvedLocation = router.getResolvedLocation();
      assertFalse(resolvedLocation.isPresent());
    }
  }

  @Nested
  class Recreate {

    @Test
    void shouldRebuildTheActiveViewInPlace() {
      router.navigate(new Location("/main"));
      Component first = router.getRenderer().getRenderedComponent(MainView.class).orElseThrow();

      NavigationOptions options =
          new NavigationOptions().setUpdateHistory(false).setRecreateFrom(MainView.class);
      AtomicBoolean rendered = new AtomicBoolean(false);
      router.navigate(new Location("/main"), options, result -> rendered.set(result.isPresent()));

      assertTrue(rendered.get());
      assertTrue(first.isDestroyed());

      Component fresh = router.getRenderer().getRenderedComponent(MainView.class).orElseThrow();
      assertNotSame(first, fresh);
    }

    @Test
    void shouldRebuildTheWholeHierarchy() {
      router.navigate(new Location("/main/5"));
      Component firstLayout =
          router.getRenderer().getRenderedComponent(MainView.class).orElseThrow();
      Component firstView = router.getRenderer().getRenderedComponent(PageView.class).orElseThrow();

      NavigationOptions options =
          new NavigationOptions().setUpdateHistory(false).setRecreateFrom(MainView.class);
      router.navigate(new Location("/main/5"), options);

      assertTrue(firstLayout.isDestroyed());
      assertTrue(firstView.isDestroyed());
      assertNotSame(firstLayout,
          router.getRenderer().getRenderedComponent(MainView.class).orElseThrow());
      assertNotSame(firstView,
          router.getRenderer().getRenderedComponent(PageView.class).orElseThrow());
    }

    @Test
    void shouldKeepTheResolvedLocationAndHistoryUntouched() {
      router.navigate(new Location("/about"));
      router.navigate(new Location("/main"));

      NavigationOptions options =
          new NavigationOptions().setUpdateHistory(false).setRecreateFrom(MainView.class);
      router.navigate(new Location("/main"), options);

      assertEquals("/main", router.getResolvedLocation().orElseThrow().getFullURI());
      assertEquals("/main", history.getLocation().orElseThrow().getFullURI());
    }

    @Test
    void shouldNavigateAsUsualForTheClassWithoutTheRenderedInstance() {
      router.navigate(new Location("/main"));
      Component first = router.getRenderer().getRenderedComponent(MainView.class).orElseThrow();

      NavigationOptions options =
          new NavigationOptions().setUpdateHistory(false).setRecreateFrom(AboutView.class);
      router.navigate(new Location("/main"), options);

      assertFalse(first.isDestroyed());
      assertSame(first, router.getRenderer().getRenderedComponent(MainView.class).orElseThrow());
    }
  }

  @Nested
  class FrameTitles {
    MockedStatic<App> mockedApp;
    MockedStatic<LocaleObserverRegistry> mockedLocaleObserverRegistry;
    LocaleObserverRegistry localeObserverRegistry;
    TranslationResolver resolver;

    @BeforeEach
    void setup() {
      registry.register("/titled", TitledView.class);
      registry.register("/literal", LiteralTitledView.class);
      registry.register("/observed", ObservedTitledView.class);
      registry.register("/untitled", UntitledObservedView.class);

      mockedApp = mockStatic(App.class);
      mockedApp.when(App::getFrames).thenCallRealMethod();
      resolver = mock(TranslationResolver.class);
      when(resolver.find(any(), any())).thenReturn(Optional.empty());
      when(resolver.find("page.title", Locale.ENGLISH)).thenReturn(Optional.of("Page"));
      mockedApp.when(App::getTranslationResolver).thenReturn(resolver);
      mockedApp.when(App::getLocale).thenReturn(Locale.ENGLISH);

      localeObserverRegistry = mock(LocaleObserverRegistry.class);
      mockedLocaleObserverRegistry = mockStatic(LocaleObserverRegistry.class);
      mockedLocaleObserverRegistry.when(LocaleObserverRegistry::getCurrent)
          .thenReturn(localeObserverRegistry);
    }

    @AfterEach
    void teardown() {
      mockedLocaleObserverRegistry.close();
      mockedApp.close();
    }

    @Test
    void shouldSetTheTranslationOfTheKeyAsTheFrameTitle() {
      AtomicReference<TitledView> view = new AtomicReference<>();

      router.navigate(new Location("/titled"), c -> view.set((TitledView) c.orElseThrow()));

      verify(view.get().frame).setTitle("Page");
    }

    @Test
    void shouldSetValueWithoutTranslationAsWritten() {
      AtomicReference<LiteralTitledView> view = new AtomicReference<>();

      router.navigate(new Location("/literal"), c -> view.set((LiteralTitledView) c.orElseThrow()));

      verify(view.get().frame).setTitle("Users");
    }

    @Test
    void shouldSetValueAsWrittenWhenTheLookupFails() {
      when(resolver.find("page.title", Locale.ENGLISH)).thenThrow(new IllegalStateException());
      AtomicReference<TitledView> view = new AtomicReference<>();

      router.navigate(new Location("/titled"), c -> view.set((TitledView) c.orElseThrow()));

      verify(view.get().frame).setTitle("page.title");
    }

    @Test
    void shouldNotSetTheTitleAfterListenersAreRemoved() {
      AtomicReference<TitledView> view = new AtomicReference<>();
      ArgumentCaptor<LocaleObserver> observer = ArgumentCaptor.forClass(LocaleObserver.class);
      router.navigate(new Location("/titled"), c -> view.set((TitledView) c.orElseThrow()));
      verify(localeObserverRegistry).register(observer.capture());

      router.removeAllListeners();
      when(resolver.find("page.title", Locale.GERMAN)).thenReturn(Optional.of("Seite"));
      mockedApp.when(App::getLocale).thenReturn(Locale.GERMAN);
      observer.getValue().onLocaleChange(new LocaleEvent(router, Locale.GERMAN));

      verify(localeObserverRegistry).unregister(observer.getValue());
      verify(view.get().frame, never()).setTitle("Seite");
    }

    @ParameterizedTest
    @ValueSource(strings = {"/titled", "/untitled"})
    void shouldSetTheTranslatedTitleAgainWhenTheLocaleChanges(String route) {
      AtomicReference<Component> view = new AtomicReference<>();
      ArgumentCaptor<LocaleObserver> observer = ArgumentCaptor.forClass(LocaleObserver.class);
      router.navigate(new Location(route), c -> view.set(c.orElseThrow()));
      verify(localeObserverRegistry).register(observer.capture());

      when(resolver.find("page.title", Locale.GERMAN)).thenReturn(Optional.of("Seite"));
      mockedApp.when(App::getLocale).thenReturn(Locale.GERMAN);
      observer.getValue().onLocaleChange(new LocaleEvent(router, Locale.GERMAN));

      verify((Frame) view.get().getWindow()).setTitle("Seite");
    }

    @Test
    void shouldKeepTheTitleOfHasFrameTitleWhenTheLocaleChanges() {
      AtomicReference<ObservedTitledView> view = new AtomicReference<>();
      ArgumentCaptor<LocaleObserver> observer = ArgumentCaptor.forClass(LocaleObserver.class);
      router.navigate(new Location("/observed"),
          c -> view.set((ObservedTitledView) c.orElseThrow()));
      verify(localeObserverRegistry).register(observer.capture());

      when(resolver.find("page.title", Locale.GERMAN)).thenReturn(Optional.of("Seite"));
      mockedApp.when(App::getLocale).thenReturn(Locale.GERMAN);
      observer.getValue().onLocaleChange(new LocaleEvent(router, Locale.GERMAN));

      InOrder titles = inOrder(view.get().frame);
      titles.verify(view.get().frame).setTitle("Page");
      titles.verify(view.get().frame).setTitle("Observed");
      verify(view.get().frame, never()).setTitle("Seite");
    }

    @Test
    void shouldKeepTitleSetByTheViewWhenTheLocaleChanges() {
      AtomicReference<TitledView> view = new AtomicReference<>();
      ArgumentCaptor<LocaleObserver> observer = ArgumentCaptor.forClass(LocaleObserver.class);
      router.navigate(new Location("/titled"), c -> view.set((TitledView) c.orElseThrow()));
      verify(localeObserverRegistry).register(observer.capture());
      view.get().frame.setTitle("Orders (3)");

      when(resolver.find("page.title", Locale.GERMAN)).thenReturn(Optional.of("Seite"));
      mockedApp.when(App::getLocale).thenReturn(Locale.GERMAN);
      observer.getValue().onLocaleChange(new LocaleEvent(router, Locale.GERMAN));

      verify(view.get().frame, never()).setTitle("Seite");
    }

    @Test
    void shouldNotSetTheTitleOfLeftViewWhenTheLocaleChanges() {
      AtomicReference<TitledView> view = new AtomicReference<>();
      ArgumentCaptor<LocaleObserver> observer = ArgumentCaptor.forClass(LocaleObserver.class);
      router.navigate(new Location("/titled"), c -> view.set((TitledView) c.orElseThrow()));
      verify(localeObserverRegistry).register(observer.capture());
      router.navigate(new Location("/literal"));

      when(resolver.find("page.title", Locale.GERMAN)).thenReturn(Optional.of("Seite"));
      mockedApp.when(App::getLocale).thenReturn(Locale.GERMAN);
      observer.getValue().onLocaleChange(new LocaleEvent(router, Locale.GERMAN));

      verify(view.get().frame, never()).setTitle("Seite");
    }
  }

  @Nested
  class ViewTransitions {
    Page page;
    ViewTransition transition;
    Runnable done;

    @BeforeEach
    void setup() {
      registry.register("/fade", FadeView.class);
      registry.register("/zoom", ZoomView.class);
      registry.register("/zoom/:id", ZoomView.class);
      registry.register("/leaving", LeavingView.class);

      page = Page.getCurrent();
      transition = mock(ViewTransition.class);
      done = mock(Runnable.class);
      when(page.startViewTransition()).thenReturn(transition);
      when(transition.onUpdate(any())).thenAnswer(invocation -> {
        Consumer<Runnable> update = invocation.getArgument(0);
        update.accept(done);
        return transition;
      });
    }

    @Test
    @SuppressWarnings("unchecked")
    void shouldExitWithInheritedEnterTransitionThenEnterAndComplete() {
      AtomicReference<Component> exiting = new AtomicReference<>();
      Consumer<Optional<? extends Component>> onComplete = mock(Consumer.class);
      router.navigate(new Location("/fade"), c -> exiting.set(c.orElseThrow()));
      clearInvocations(transition, done);

      router.navigate(new Location("/zoom"), onComplete);

      InOrder order = inOrder(transition, done, onComplete);
      order.verify(transition).exit(exiting.get(), ViewTransition.FADE);
      order.verify(transition).enter(any(ZoomView.class), eq(ViewTransition.ZOOM));
      order.verify(done).run();
      order.verify(onComplete).accept(any());
      order.verify(transition).start();
    }

    @Test
    void shouldExitWithTheExitTransitionOfTheLeavingView() {
      AtomicReference<Component> exiting = new AtomicReference<>();
      router.navigate(new Location("/leaving"), c -> exiting.set(c.orElseThrow()));
      clearInvocations(transition, done);

      router.navigate(new Location("/about"));

      verify(transition).exit(exiting.get(), ViewTransition.SLIDE_LEFT);
      verify(transition, never()).enter(any(), any());
      verify(done).run();
    }

    @Test
    void shouldEnterWithoutExitOnTheFirstNavigation() {
      router.navigate(new Location("/zoom"));

      verify(transition, never()).exit(any(), any());
      verify(transition).enter(any(ZoomView.class), eq(ViewTransition.ZOOM));
      verify(transition).start();
    }

    @Test
    void shouldNotStartTransitionWhenNavigatingToTheSameView() {
      router.navigate(new Location("/zoom/1"));

      router.navigate(new Location("/zoom/2"));

      verify(page).startViewTransition();
    }

    @Test
    void shouldNotExitWhenTheExitingViewHasNoTransition() {
      router.navigate(new Location("/about"));

      router.navigate(new Location("/zoom"));

      verify(transition, never()).exit(any(), any());
      verify(transition).enter(any(ZoomView.class), eq(ViewTransition.ZOOM));
    }

    @Test
    void shouldCompleteWithoutEnterWhenTheTargetIsVetoed() {
      AtomicReference<Optional<? extends Component>> result = new AtomicReference<>();
      router.onWillEnter(event -> event.veto(true));

      router.navigate(new Location("/zoom"), result::set);

      verify(transition, never()).enter(any(), any());
      verify(done).run();
      assertTrue(result.get().isEmpty());
    }
  }

  static Frame mockTitledFrame() {
    Frame frame = mock(Frame.class);
    AtomicReference<String> title = new AtomicReference<>();
    when(frame.setTitle(any())).thenAnswer(invocation -> {
      title.set(invocation.getArgument(0));

      return frame;
    });
    when(frame.getTitle()).thenAnswer(invocation -> title.get());

    return frame;
  }

  @NodeName("view-nonregistered")
  public static class NonRegisteredView extends ElementCompositeContainer {
    // Mock implementation
  }


  @NodeName("view-about")
  public static class AboutView extends ElementCompositeContainer {
    // Mock implementation
  }

  @NodeName("view-fade")
  @RouteTransition(enter = ViewTransition.FADE)
  public static class FadeView extends ElementCompositeContainer {
  }

  @NodeName("view-zoom")
  @RouteTransition(enter = ViewTransition.ZOOM)
  public static class ZoomView extends ElementCompositeContainer {
  }

  @NodeName("view-leaving")
  @RouteTransition(exit = ViewTransition.SLIDE_LEFT)
  public static class LeavingView extends ElementCompositeContainer {
  }

  @NodeName("view-titled")
  @FrameTitle("page.title")
  public static class TitledView extends ElementCompositeContainer {
    final Frame frame = mockTitledFrame();

    @Override
    public Window getWindow() {
      return frame;
    }
  }

  @NodeName("view-literal-titled")
  @FrameTitle("Users")
  public static class LiteralTitledView extends ElementCompositeContainer {
    final Frame frame = mockTitledFrame();

    @Override
    public Window getWindow() {
      return frame;
    }
  }

  @NodeName("view-observed-titled")
  @FrameTitle("page.title")
  public static class ObservedTitledView extends ElementCompositeContainer
      implements HasFrameTitle {
    final Frame frame = mockTitledFrame();

    @Override
    public Window getWindow() {
      return frame;
    }

    @Override
    public String getFrameTitle(NavigationContext context, ParametersBag parameters) {
      return "Observed";
    }
  }

  @NodeName("view-untitled-observed")
  @FrameTitle("page.title")
  public static class UntitledObservedView extends ElementCompositeContainer
      implements HasFrameTitle {
    final Frame frame = mockTitledFrame();

    @Override
    public Window getWindow() {
      return frame;
    }

    @Override
    public String getFrameTitle(NavigationContext context, ParametersBag parameters) {
      return null;
    }
  }

  @NodeName("view-main")
  public static class MainView extends ElementCompositeContainer implements RouteOutlet {
    private Map<Class<? extends Component>, Component> components = new HashMap<>();

    @Override
    public void showRouteContent(Component component) {
      components.put(component.getClass(), component);
    }

    @Override
    public void removeRouteContent(Component component) {
      components.remove(component.getClass());
    }
  }

  @NodeName("view-page")
  public static class PageView extends ElementCompositeContainer implements WillEnterObserver,
      DidEnterObserver, WillLeaveObserver, DidLeaveObserver, ActivateObserver {
    boolean onDidLeaveInvoked = false;
    boolean onWillLeaveInvoked = false;
    boolean onDidEnterInvoked = false;
    boolean onWillEnterInvoked = false;
    boolean onActivateInvoked = false;

    @Override
    public void onDidEnter(DidEnterEvent event, ParametersBag parameters) {
      onDidEnterInvoked = true;
    }

    @Override
    public void onWillEnter(WillEnterEvent event, ParametersBag parameters) {
      onWillEnterInvoked = true;
      event.accept();
    }

    @Override
    public void onActivate(ActivateEvent event, ParametersBag parameters) {
      onActivateInvoked = true;
    }

    @Override
    public void onDidLeave(DidLeaveEvent event, ParametersBag parameters) {
      onDidLeaveInvoked = true;
    }

    @Override
    public void onWillLeave(WillLeaveEvent event, ParametersBag parameters) {
      onWillLeaveInvoked = true;
      event.accept();
    }
  }
}

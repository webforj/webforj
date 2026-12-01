package com.webforj.spring.devtools.browser;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import com.webforj.devtools.browser.BrowserOpener;
import com.webforj.devtools.livereload.LiveReloadLifecycle;
import java.net.InetAddress;
import java.net.URI;
import java.util.concurrent.CompletableFuture;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.Mock;
import org.mockito.MockitoAnnotations;
import org.springframework.boot.context.event.ApplicationReadyEvent;
import org.springframework.core.env.Environment;

class BrowserLauncherTest {
  private static final String OPENED_PROPERTY = "webforj.devtools.browser-opened";
  private static final URI ADDRESS = URI.create("http://localhost:8080");

  private BrowserLauncher browserLauncher;

  @Mock
  private Environment mockEnvironment;

  @Mock
  private BrowserOpener opener;

  @Mock
  private LiveReloadLifecycle liveReload;

  @BeforeEach
  void setUp() {
    MockitoAnnotations.openMocks(this);
    browserLauncher = new BrowserLauncher(mockEnvironment, opener, liveReload);
  }

  @AfterEach
  void tearDown() {
    System.clearProperty(OPENED_PROPERTY);
  }

  @Test
  void shouldOpenTheBrowserWhenNoPageIsConnected() {
    stubAddress();
    when(opener.open(ADDRESS)).thenReturn(CompletableFuture.completedFuture(true));

    browserLauncher.onApplicationReady(mock(ApplicationReadyEvent.class));

    verify(opener).open(ADDRESS);
    assertEquals("true", System.getProperty(OPENED_PROPERTY));
  }

  @Test
  void shouldReuseThePageOfAnEarlierRun() {
    stubAddress();
    when(liveReload.hasPage(ADDRESS)).thenReturn(true);

    browserLauncher.onApplicationReady(mock(ApplicationReadyEvent.class));

    verify(opener, never()).open(any());
    assertEquals("true", System.getProperty(OPENED_PROPERTY));
  }

  @Test
  void shouldOpenTheBrowserWithoutLiveReload() {
    stubAddress();
    when(opener.open(ADDRESS)).thenReturn(CompletableFuture.completedFuture(true));

    new BrowserLauncher(mockEnvironment, opener, null)
        .onApplicationReady(mock(ApplicationReadyEvent.class));

    verify(opener).open(ADDRESS);
  }

  @Test
  void shouldNotMarkTheBrowserAsOpenedWhenItDidNotOpen() {
    stubAddress();
    when(opener.open(ADDRESS)).thenReturn(CompletableFuture.completedFuture(false));

    browserLauncher.onApplicationReady(mock(ApplicationReadyEvent.class));

    assertNull(System.getProperty(OPENED_PROPERTY));
  }

  @Test
  void shouldKeepTheBrowserMarkedAsOpenedWhileTheCommandRuns() {
    stubAddress();
    when(opener.open(ADDRESS)).thenReturn(new CompletableFuture<>());

    browserLauncher.onApplicationReady(mock(ApplicationReadyEvent.class));

    assertEquals("true", System.getProperty(OPENED_PROPERTY));
  }

  @Test
  void shouldOpenTheBrowserOnlyOncePerProcess() {
    stubAddress();
    System.setProperty(OPENED_PROPERTY, "true");

    browserLauncher.onApplicationReady(mock(ApplicationReadyEvent.class));

    verify(opener, never()).open(any());
  }

  @Test
  void shouldNotOpenTheBrowserWhenItIsNotEnabled() {
    when(mockEnvironment.getProperty("webforj.devtools.browser.open", Boolean.class, false))
        .thenReturn(false);

    browserLauncher.onApplicationReady(mock(ApplicationReadyEvent.class));

    verify(opener, never()).open(any());
  }

  @Test
  void shouldNotFailTheStartWhenTheAddressIsNotValid() {
    stubAddress();
    when(mockEnvironment.getProperty("webforj.servlet-mapping", "/*")).thenReturn("/my app/*");
    ApplicationReadyEvent event = mock(ApplicationReadyEvent.class);

    assertDoesNotThrow(() -> browserLauncher.onApplicationReady(event));
    verify(opener, never()).open(any());
  }


  @Test
  void shouldBuildUrlWithDefaultLocalhostHost() {
    when(mockEnvironment.getProperty("server.port", Integer.class, 8080)).thenReturn(8080);
    when(mockEnvironment.getProperty("webforj.servlet-mapping", "/*")).thenReturn("/*");
    when(mockEnvironment.getProperty("server.ssl.enabled", Boolean.class, false)).thenReturn(false);
    when(mockEnvironment.getProperty("webforj.devtools.browser.host", "localhost"))
        .thenReturn("localhost");

    String url = browserLauncher.buildUrl();

    assertEquals("http://localhost:8080", url);
  }

  @Test
  void shouldBuildUrlWithHostnameHost() throws Exception {
    when(mockEnvironment.getProperty("server.port", Integer.class, 8080)).thenReturn(8080);
    when(mockEnvironment.getProperty("webforj.servlet-mapping", "/*")).thenReturn("/*");
    when(mockEnvironment.getProperty("server.ssl.enabled", Boolean.class, false)).thenReturn(false);
    when(mockEnvironment.getProperty("webforj.devtools.browser.host", "localhost"))
        .thenReturn("hostname");

    String url = browserLauncher.buildUrl();
    String expectedHostname = InetAddress.getLocalHost().getHostName();

    assertEquals("http://" + expectedHostname + ":8080", url);
  }

  @Test
  void shouldBuildUrlWithIpAddressHost() throws Exception {
    when(mockEnvironment.getProperty("server.port", Integer.class, 8080)).thenReturn(8080);
    when(mockEnvironment.getProperty("webforj.servlet-mapping", "/*")).thenReturn("/*");
    when(mockEnvironment.getProperty("server.ssl.enabled", Boolean.class, false)).thenReturn(false);
    when(mockEnvironment.getProperty("webforj.devtools.browser.host", "localhost"))
        .thenReturn("ip-address");

    String url = browserLauncher.buildUrl();
    String expectedIpAddress = InetAddress.getLocalHost().getHostAddress();

    assertEquals("http://" + expectedIpAddress + ":8080", url);
  }

  @Test
  void shouldBuildUrlWithAllCustomSettings() {
    when(mockEnvironment.getProperty("server.port", Integer.class, 8080)).thenReturn(9090);
    when(mockEnvironment.getProperty("webforj.servlet-mapping", "/*")).thenReturn("/revamped/*");
    when(mockEnvironment.getProperty("server.ssl.enabled", Boolean.class, false)).thenReturn(true);
    when(mockEnvironment.getProperty("webforj.devtools.browser.host", "localhost"))
        .thenReturn("localhost");

    String url = browserLauncher.buildUrl();

    assertEquals("https://localhost:9090/revamped", url);
  }

  private void stubAddress() {
    when(mockEnvironment.getProperty("webforj.devtools.browser.open", Boolean.class, false))
        .thenReturn(true);
    when(mockEnvironment.getProperty("server.port", Integer.class, 8080)).thenReturn(8080);
    when(mockEnvironment.getProperty("webforj.servlet-mapping", "/*")).thenReturn("/*");
    when(mockEnvironment.getProperty("server.ssl.enabled", Boolean.class, false)).thenReturn(false);
    when(mockEnvironment.getProperty("webforj.devtools.browser.host", "localhost"))
        .thenReturn("localhost");
  }
}

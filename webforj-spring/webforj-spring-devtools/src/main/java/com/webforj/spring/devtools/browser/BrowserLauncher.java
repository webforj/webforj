package com.webforj.spring.devtools.browser;

import com.webforj.devtools.browser.BrowserOpener;
import com.webforj.devtools.livereload.LiveReloadLifecycle;
import java.lang.System.Logger;
import java.lang.System.Logger.Level;
import java.net.InetAddress;
import java.net.URI;
import org.springframework.boot.context.event.ApplicationReadyEvent;
import org.springframework.boot.web.server.context.WebServerInitializedEvent;
import org.springframework.context.event.EventListener;
import org.springframework.core.env.Environment;

/**
 * Opens the application in the browser when it starts in development mode, unless a page of an
 * earlier run is still open.
 *
 * @author Hyyan Abo Fakher
 * @since 25.03
 */
public class BrowserLauncher {
  private static final Logger LOG = System.getLogger(BrowserLauncher.class.getName());

  /**
   * JVM wide marker that the browser has been opened. It is a system property because it must
   * survive a restart, where a static field would not since it lives on the restart classloader
   * that DevTools discards.
   */
  private static final String OPENED_PROPERTY = "webforj.devtools.browser-opened";
  private final Environment environment;
  private final BrowserOpener opener;
  private final LiveReloadLifecycle liveReload;
  private Integer serverPort;

  BrowserLauncher(Environment environment, BrowserOpener opener, LiveReloadLifecycle liveReload) {
    this.environment = environment;
    this.opener = opener;
    this.liveReload = liveReload;
  }

  /**
   * Sets the server port when the web server is initialized.
   *
   * @param event the web server initialized event
   */
  @EventListener
  public void onWebServerInitialized(WebServerInitializedEvent event) {
    this.serverPort = event.getWebServer().getPort();
  }

  /**
   * Opens the browser when the application is ready.
   *
   * @param event the application ready event
   */
  @EventListener
  public void onApplicationReady(ApplicationReadyEvent event) {
    if (Boolean.FALSE
        .equals(environment.getProperty("webforj.devtools.browser.open", Boolean.class, false))) {
      return;
    }

    // The browser opens once on the first launch and stays put across every later restart.
    if (System.getProperty(OPENED_PROPERTY) != null) {
      LOG.log(Level.DEBUG, "Browser already opened for this application, skipping");

      return;
    }

    String url = buildUrl();
    URI address;
    try {
      address = URI.create(url);
    } catch (IllegalArgumentException e) {
      LOG.log(Level.WARNING, "Could not open the browser, the address " + url + " is not valid", e);

      return;
    }

    if (liveReload != null && liveReload.hasPage(address)) {
      LOG.log(Level.INFO, "Reusing the open browser page at: {0}", address);
      System.setProperty(OPENED_PROPERTY, "true");

      return;
    }

    markBrowserAsOpened(address.toString());
    opener.open(address).thenAccept(opened -> {
      if (!Boolean.TRUE.equals(opened)) {
        System.clearProperty(OPENED_PROPERTY);
      }
    });
  }

  String buildUrl() {
    if (serverPort == null) {
      serverPort = environment.getProperty("server.port", Integer.class, 8080);
    }

    // Get the servlet mapping from webforj configuration
    String servletMapping = environment.getProperty("webforj.servlet-mapping", "/*");

    // Build the URL path
    String path = "";
    if (!servletMapping.equals("/*")) {
      // Remove the wildcard patterns
      path = servletMapping.replace("/*", "").replace("*", "");
      if (!path.startsWith("/")) {
        path = "/" + path;
      }
    }

    boolean sslEnabled = environment.getProperty("server.ssl.enabled", Boolean.class, false);
    String protocol = sslEnabled ? "https" : "http";

    // Determine host to use
    String host = "localhost";
    String hostType = environment.getProperty("webforj.devtools.browser.host", "localhost");

    switch (hostType.toUpperCase()) {
      case "HOSTNAME":
        try {
          host = InetAddress.getLocalHost().getHostName();
        } catch (Exception e) {
          LOG.log(Level.WARNING, "Could not determine machine hostname, using localhost", e);
        }
        break;
      case "IP-ADDRESS":
        try {
          host = InetAddress.getLocalHost().getHostAddress();
        } catch (Exception e) {
          LOG.log(Level.WARNING, "Could not determine machine IP address, using localhost", e);
        }
        break;
      default:
        break;
    }

    return String.format("%s://%s:%d%s", protocol, host, serverPort, path);
  }

  private static void markBrowserAsOpened(String url) {
    System.setProperty(OPENED_PROPERTY, "true");
    LOG.log(Level.INFO, "Opening the browser at: {0}", url);
  }
}

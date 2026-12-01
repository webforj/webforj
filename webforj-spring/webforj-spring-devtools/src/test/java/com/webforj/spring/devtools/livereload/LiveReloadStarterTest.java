package com.webforj.spring.devtools.livereload;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

import com.webforj.devtools.livereload.LiveReloadLifecycle;
import java.io.IOException;
import java.net.ServerSocket;
import java.util.Map;
import org.junit.jupiter.api.Test;
import org.springframework.boot.SpringApplication;
import org.springframework.boot.autoconfigure.EnableAutoConfiguration;
import org.springframework.context.support.GenericApplicationContext;
import org.springframework.core.env.MapPropertySource;

class LiveReloadStarterTest {

  @Test
  void shouldStartTheLiveReloadBeforeTheContextBuildsItsBeans() throws IOException {
    try (GenericApplicationContext context =
        createContext(Map.of("webforj.devtools.livereload.enabled", "true",
            "webforj.devtools.livereload.websocket-port", String.valueOf(findFreePort())))) {
      new LiveReloadStarter(new SpringApplication(), new String[0]).contextPrepared(context);

      LiveReloadLifecycle lifecycle =
          (LiveReloadLifecycle) context.getBeanFactory().getSingleton("liveReloadLifecycle");
      try {
        assertTrue(lifecycle.isRunning());
      } finally {
        lifecycle.stop();
      }
    }
  }

  @Test
  void shouldStopTheLiveReloadWhenTheContextCloses() throws IOException {
    GenericApplicationContext context = createContext(Map.of("webforj.devtools.livereload.enabled",
        "true", "webforj.devtools.livereload.websocket-port", String.valueOf(findFreePort())));
    new LiveReloadStarter(new SpringApplication(), new String[0]).contextPrepared(context);
    LiveReloadLifecycle lifecycle =
        (LiveReloadLifecycle) context.getBeanFactory().getSingleton("liveReloadLifecycle");
    try {
      context.refresh();
      context.close();

      assertFalse(lifecycle.isRunning());
    } finally {
      lifecycle.stop();
    }
  }

  @Test
  void shouldStopTheLiveReloadWhenTheRunFails() throws IOException {
    try (GenericApplicationContext context =
        createContext(Map.of("webforj.devtools.livereload.enabled", "true",
            "webforj.devtools.livereload.websocket-port", String.valueOf(findFreePort())))) {
      LiveReloadStarter starter = new LiveReloadStarter(new SpringApplication(), new String[0]);
      starter.contextPrepared(context);
      LiveReloadLifecycle lifecycle =
          (LiveReloadLifecycle) context.getBeanFactory().getSingleton("liveReloadLifecycle");
      try {
        starter.failed(context, new IllegalStateException("the context failed to start"));

        assertFalse(lifecycle.isRunning());
      } finally {
        lifecycle.stop();
      }
    }
  }

  @Test
  void shouldNotStartTheLiveReloadOfTheContextWithParent() throws IOException {
    try (GenericApplicationContext parent = new GenericApplicationContext();
        GenericApplicationContext context =
            createContext(Map.of("webforj.devtools.livereload.enabled", "true",
                "webforj.devtools.livereload.websocket-port", String.valueOf(findFreePort())))) {
      context.setParent(parent);

      new LiveReloadStarter(new SpringApplication(), new String[0]).contextPrepared(context);

      assertFalse(context.getBeanFactory().containsSingleton("liveReloadLifecycle"));
    }
  }

  @Test
  void shouldNotStartTheLiveReloadWhenOnePropertyExcludesItsConfiguration() throws IOException {
    try (GenericApplicationContext context =
        createContext(Map.of("webforj.devtools.livereload.enabled", "true",
            "webforj.devtools.livereload.websocket-port", String.valueOf(findFreePort()),
            "spring.autoconfigure.exclude", LiveReloadSocketConfiguration.class.getName()))) {
      new LiveReloadStarter(new SpringApplication(), new String[0]).contextPrepared(context);

      assertFalse(context.getBeanFactory().containsSingleton("liveReloadLifecycle"));
    }
  }

  @Test
  void shouldNotStartTheLiveReloadWhenTheApplicationExcludesItsConfiguration() throws IOException {
    try (GenericApplicationContext context =
        createContext(Map.of("webforj.devtools.livereload.enabled", "true",
            "webforj.devtools.livereload.websocket-port", String.valueOf(findFreePort())))) {
      new LiveReloadStarter(new SpringApplication(ExcludingApplication.class), new String[0])
          .contextPrepared(context);

      assertFalse(context.getBeanFactory().containsSingleton("liveReloadLifecycle"));
    }
  }

  @Test
  void shouldNotStartTheLiveReloadWhenItIsNotEnabled() {
    try (GenericApplicationContext context = createContext(Map.of())) {
      new LiveReloadStarter(new SpringApplication(), new String[0]).contextPrepared(context);

      assertFalse(context.getBeanFactory().containsSingleton("liveReloadLifecycle"));
    }
  }

  private static GenericApplicationContext createContext(Map<String, Object> properties) {
    GenericApplicationContext context = new GenericApplicationContext();
    context.getEnvironment().getPropertySources()
        .addFirst(new MapPropertySource("test", properties));

    return context;
  }

  private static int findFreePort() throws IOException {
    try (ServerSocket socket = new ServerSocket(0)) {
      return socket.getLocalPort();
    }
  }

  @EnableAutoConfiguration(exclude = LiveReloadSocketConfiguration.class)
  static class ExcludingApplication {
  }
}

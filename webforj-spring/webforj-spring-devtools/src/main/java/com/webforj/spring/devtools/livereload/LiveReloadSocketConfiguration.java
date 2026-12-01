package com.webforj.spring.devtools.livereload;

import com.webforj.devtools.livereload.LiveReloadLifecycle;
import com.webforj.devtools.livereload.LiveReloadOptions;
import com.webforj.spring.SpringConfigurationProperties;
import org.springframework.boot.autoconfigure.condition.ConditionalOnClass;
import org.springframework.boot.autoconfigure.condition.ConditionalOnMissingBean;
import org.springframework.boot.autoconfigure.condition.ConditionalOnProperty;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;

/**
 * Registers the live reload lifecycle and its Spring listeners.
 *
 * <p>
 * The lifecycle and the listeners that start it run on the live reload property alone, so the
 * reload server and its receivers come up whether or not Spring DevTools is on the classpath. The
 * listener that turns Spring DevTools classpath events into resource updates registers only when
 * Spring DevTools is present, since those events come from its classpath watcher.
 * </p>
 *
 * @author Hyyan Abo Fakher
 * @since 25.02
 */
@Configuration
@ConditionalOnProperty(prefix = "webforj.devtools.livereload", name = "enabled",
    havingValue = "true", matchIfMissing = false)
public class LiveReloadSocketConfiguration {

  /**
   * Creates the live reload lifecycle owned by the context, stopped on teardown.
   *
   * @return the live reload lifecycle
   */
  @Bean(destroyMethod = "stop")
  @ConditionalOnMissingBean
  LiveReloadLifecycle liveReloadLifecycle() {
    return new LiveReloadLifecycle();
  }

  /**
   * Creates the listener that brings the live reload up on every context start.
   *
   * @param properties the webforJ configuration bound by the Spring integration
   * @param lifecycle the live reload lifecycle owned by the context
   * @return the context start to live reload listener
   */
  @Bean
  LiveReloadListener liveReloadListener(SpringConfigurationProperties properties,
      LiveReloadLifecycle lifecycle) {
    return new LiveReloadListener(lifecycle, readOptions(properties.getDevtools().getLivereload()));
  }

  /**
   * Creates the listener that notifies the connected browsers before a context close.
   *
   * @param lifecycle the live reload lifecycle owned by the context
   * @return the context close to browser notice listener
   */
  @Bean
  LiveReloadRestartListener liveReloadRestartListener(LiveReloadLifecycle lifecycle) {
    return new LiveReloadRestartListener(lifecycle);
  }

  /**
   * Creates the listener that turns a static resource change into a resource update for the
   * connected browsers.
   *
   * @param lifecycle the live reload lifecycle owned by the context
   * @return the static resource change to resource update listener
   */
  @Bean
  @ConditionalOnClass(name = "org.springframework.boot.devtools.classpath.ClassPathChangedEvent")
  @ConditionalOnProperty(prefix = "webforj.devtools.livereload", name = "static-resources-enabled",
      havingValue = "true", matchIfMissing = true)
  LiveReloadResourceChangeListener liveReloadResourceChangeListener(LiveReloadLifecycle lifecycle) {
    return new LiveReloadResourceChangeListener(lifecycle);
  }

  static LiveReloadOptions readOptions(SpringConfigurationProperties.LiveReload livereload) {
    LiveReloadOptions options = new LiveReloadOptions().setEnabled(true);
    if (livereload.getWebsocketPort() != null) {
      options.setWebsocketPort(livereload.getWebsocketPort());
    }

    if (livereload.getStaticResourcesEnabled() != null) {
      options.setStaticResourcesEnabled(livereload.getStaticResourcesEnabled());
    }

    return options;
  }
}

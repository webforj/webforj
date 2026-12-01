package com.webforj.spring.devtools.livereload;

import com.webforj.devtools.livereload.LiveReloadLifecycle;
import com.webforj.spring.SpringConfigurationProperties;
import java.util.Arrays;
import java.util.List;
import org.springframework.beans.factory.support.DefaultSingletonBeanRegistry;
import org.springframework.boot.SpringApplication;
import org.springframework.boot.SpringApplicationRunListener;
import org.springframework.boot.autoconfigure.EnableAutoConfiguration;
import org.springframework.boot.context.properties.bind.Bindable;
import org.springframework.boot.context.properties.bind.Binder;
import org.springframework.context.ConfigurableApplicationContext;
import org.springframework.core.annotation.AnnotatedElementUtils;

/**
 * Starts the live reload before the Spring context builds its beans.
 *
 * <p>
 * A page of an earlier run keeps looking for the reload server. With the server up from the start
 * of the run, that page is connected again by the time the application is ready, so the browser
 * launcher sees it and opens no second page. A context with a parent starts no live reload of its
 * own, the one of the parent serves it. An application that excludes
 * {@link LiveReloadSocketConfiguration} starts none either.
 * </p>
 *
 * @author Hyyan Abo Fakher
 * @since 26.10
 */
public final class LiveReloadStarter implements SpringApplicationRunListener {
  static final String LIFECYCLE_BEAN_NAME = "liveReloadLifecycle";
  private static final String CONFIGURATION = LiveReloadSocketConfiguration.class.getName();
  private final SpringApplication application;
  private LiveReloadLifecycle lifecycle;

  /**
   * Creates the starter of the given application run.
   *
   * @param application the application that runs
   * @param args the arguments of the run
   */
  public LiveReloadStarter(SpringApplication application, String[] args) {
    this.application = application;
  }

  /**
   * {@inheritDoc}
   */
  @Override
  public void contextPrepared(ConfigurableApplicationContext context) {
    SpringConfigurationProperties.LiveReload properties = Binder.get(context.getEnvironment())
        .bind("webforj.devtools.livereload", SpringConfigurationProperties.LiveReload.class)
        .orElse(null);
    if (context.getParent() != null || properties == null
        || !Boolean.TRUE.equals(properties.getEnabled()) || isExcluded(context)) {
      return;
    }

    lifecycle = new LiveReloadLifecycle();
    lifecycle.start(LiveReloadSocketConfiguration.readOptions(properties));
    context.getBeanFactory().registerSingleton(LIFECYCLE_BEAN_NAME, lifecycle);
    if (context.getBeanFactory() instanceof DefaultSingletonBeanRegistry registry) {
      registry.registerDisposableBean(LIFECYCLE_BEAN_NAME, lifecycle::stop);
    }
  }

  /**
   * {@inheritDoc}
   */
  @Override
  public void failed(ConfigurableApplicationContext context, Throwable exception) {
    if (lifecycle != null) {
      lifecycle.stop();
    }
  }

  private boolean isExcluded(ConfigurableApplicationContext context) {
    List<String> excluded = Binder.get(context.getEnvironment())
        .bind("spring.autoconfigure.exclude", Bindable.listOf(String.class)).orElse(List.of());
    if (excluded.contains(CONFIGURATION)) {
      return true;
    }

    for (Object source : application.getAllSources()) {
      if (source instanceof Class<?> type && isExcludedBy(type)) {
        return true;
      }
    }

    return false;
  }

  private static boolean isExcludedBy(Class<?> type) {
    EnableAutoConfiguration annotation =
        AnnotatedElementUtils.findMergedAnnotation(type, EnableAutoConfiguration.class);
    if (annotation == null) {
      return false;
    }

    return Arrays.asList(annotation.exclude()).contains(LiveReloadSocketConfiguration.class)
        || Arrays.asList(annotation.excludeName()).contains(CONFIGURATION);
  }
}

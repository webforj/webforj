package com.webforj.spring;

import com.webforj.App;
import com.webforj.annotation.Routify;
import com.webforj.conceiver.DefaultConceiver;
import com.webforj.conceiver.exception.ConceiverException;
import com.webforj.router.annotation.Route;
import java.lang.System.Logger;
import org.springframework.beans.BeanInstantiationException;
import org.springframework.beans.factory.support.BeanDefinitionRegistry;
import org.springframework.context.ApplicationContext;
import org.springframework.context.ConfigurableApplicationContext;
import org.springframework.core.env.Environment;

/**
 * A spring conceiver that uses Spring to provide beans.
 *
 * @author Hyyan Abo Fakher
 * @since 25.02
 */
public class SpringConceiver extends DefaultConceiver {
  private static final Logger logger = System.getLogger(SpringConceiver.class.getName());

  private volatile Boolean liveReloadEnabled;

  /**
   * {@inheritDoc}
   */
  @Override
  public <T> T get(Class<T> classOfT) {
    ApplicationContext context = getApplicationContext();

    logger.log(Logger.Level.DEBUG, "Resolving instance of {0} via SpringConceiver",
        classOfT.getName());

    try {
      // App classes ALWAYS get fresh instances - never use Spring beans
      if (classOfT.isAnnotationPresent(Routify.class) || App.class.isAssignableFrom(classOfT)) {
        logger.log(Logger.Level.DEBUG,
            "Class {0} is a webforj App, creating fresh instance with DI (ignoring Spring beans)",
            classOfT.getName());
        return context.getAutowireCapableBeanFactory().createBean(classOfT);
      }

      if (isLiveReloadEnabled(context) && classOfT.isAnnotationPresent(Route.class)) {
        updateRouteDefinition(context, classOfT);
      }

      String[] beanNames = context.getBeanNamesForType(classOfT);

      if (beanNames.length == 1) {
        logger.log(Logger.Level.DEBUG, "Using Spring bean for {0} (respects scope automatically)",
            classOfT.getName());
        return context.getBean(classOfT);
      } else if (beanNames.length > 1) {
        logger.log(Logger.Level.DEBUG,
            "Multiple beans of type {0} found, creating new instance with DI", classOfT.getName());
        return createWithAmbiguousBeans(context, classOfT, beanNames.length);
      } else {
        logger.log(Logger.Level.DEBUG, "No bean of type {0} found, creating new instance with DI",
            classOfT.getName());
        return context.getAutowireCapableBeanFactory().createBean(classOfT);
      }
    } catch (ConceiverException e) {
      throw e;
    } catch (Exception e) {
      throw new ConceiverException("SpringConceiver failed to instantiate " + classOfT.getName()
          + ". Check Spring configuration and dependencies.", e);
    }
  }

  private <T> T createWithAmbiguousBeans(ApplicationContext context, Class<T> classOfT,
      int beanCount) {
    try {
      return context.getAutowireCapableBeanFactory().createBean(classOfT);
    } catch (BeanInstantiationException e) {
      throw new ConceiverException(String
          .format("Unable to create instance of %s. Multiple beans of this type (%d) exist in the "
              + "Spring context. Consider using @Primary annotation or qualifying the bean to "
              + "resolve autowiring conflicts.", classOfT.getName(), beanCount),
          e);
    }
  }

  /**
   * Gets the ApplicationContext.
   *
   * @return the ApplicationContext
   * @throws ConceiverException if the ApplicationContext is not available
   */
  private ApplicationContext getApplicationContext() {
    var context = ContextHolder.getContext();
    if (context == null) {
      throw new ConceiverException("No ApplicationContext available. "
          + "SpringConceiver requires Spring context to be properly initialized.");
    }

    return context;
  }

  private boolean isLiveReloadEnabled(ApplicationContext context) {
    Boolean enabled = liveReloadEnabled;
    if (enabled == null) {
      Environment environment = context.getEnvironment();
      enabled = Boolean.parseBoolean(
          environment.getProperty(ComponentRegistrar.LIVE_RELOAD_ENABLED_KEY, "false"));
      liveReloadEnabled = enabled;
    }

    return enabled;
  }

  @SuppressWarnings("resource")
  private void updateRouteDefinition(ApplicationContext context, Class<?> routeClass) {
    if (!(context instanceof ConfigurableApplicationContext configurableContext)) {
      return;
    }

    ComponentRegistrar registrar =
        configurableContext.getBeanProvider(ComponentRegistrar.class).getIfAvailable();
    if (registrar != null) {
      registrar.updateRouteDefinition((BeanDefinitionRegistry) configurableContext.getBeanFactory(),
          routeClass);
    }
  }
}

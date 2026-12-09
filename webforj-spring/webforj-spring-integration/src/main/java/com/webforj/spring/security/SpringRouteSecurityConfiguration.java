package com.webforj.spring.security;

import com.webforj.router.history.Location;
import com.webforj.router.security.RouteSecurityConfiguration;
import java.util.Optional;

/**
 * Spring Security configuration implementation of {@link RouteSecurityConfiguration}.
 *
 * @author Hyyan Abo Fakher
 * @since 25.10
 */
public class SpringRouteSecurityConfiguration implements RouteSecurityConfiguration {

  private final SpringSecurityConfigurationProperties properties;

  /**
   * Creates the configuration that reads the given security properties.
   *
   * @param properties the webforJ security properties of the application
   */
  public SpringRouteSecurityConfiguration(SpringSecurityConfigurationProperties properties) {
    this.properties = properties;
  }

  /**
   * {@inheritDoc}
   */
  @Override
  public boolean isEnabled() {
    return Boolean.TRUE.equals(properties.getEnabled());
  }

  /**
   * {@inheritDoc}
   */
  @Override
  public boolean isSecureByDefault() {
    return Boolean.TRUE.equals(properties.getSecureByDefault());
  }

  /**
   * {@inheritDoc}
   */
  @Override
  public Optional<Location> getAuthenticationLocation() {
    String path = properties.getAuthenticationPath();
    return Optional.of(path != null ? path : "/login").map(Location::new);
  }

  /**
   * {@inheritDoc}
   */
  @Override
  public Optional<Location> getDenyLocation() {
    String path = properties.getDenyPath();
    if (path != null) {
      return Optional.of(new Location(path));
    }

    return RouteSecurityConfiguration.super.getDenyLocation();
  }
}

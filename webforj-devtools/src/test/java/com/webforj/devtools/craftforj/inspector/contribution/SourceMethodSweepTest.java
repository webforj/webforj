package com.webforj.devtools.craftforj.inspector.contribution;

import static org.junit.jupiter.api.Assertions.assertEquals;

import com.webforj.devtools.craftforj.inspector.contribution.content.IconContribution;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.ServiceLoader;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;

@DisplayName("Source method sweep")
class SourceMethodSweepTest {

  @Test
  @DisplayName("should write a method the component has, for every contributed property")
  void shouldNameExistingMethod() throws ReflectiveOperationException {
    List<String> missing = new ArrayList<>();
    for (FeatureHandler handler : ServiceLoader.load(FeatureHandler.class)) {
      // The icon is written by the definition writer as a pool and a name, not by one setter
      if (!(handler instanceof ConcernContribution<?>) || handler.getSourceGenerator() != null
          || handler instanceof IconContribution) {
        continue;
      }

      Class<?> owner = findOwner(handler);
      String method = handler.getSourceMethodName(readPropertyName(handler));
      if (owner == null || !hasMethod(owner, method)) {
        missing.add(handler.getClass().getSimpleName() + " writes " + method + " on "
            + (owner == null ? "an accessor that does not exist" : owner.getSimpleName()));
      }
    }

    assertEquals(List.of(), missing);
  }

  private static Class<?> findOwner(FeatureHandler handler) {
    Class<?> type = handler.getFeatureInterface();
    String accessor = handler.getSourceAccessor();
    if (accessor == null) {
      return type;
    }

    return Arrays.stream(type.getMethods()).filter(method -> method.getName().equals(accessor))
        .map(Method::getReturnType).findFirst().orElse(null);
  }

  private static boolean hasMethod(Class<?> type, String name) {
    return Arrays.stream(type.getMethods()).anyMatch(method -> method.getName().equals(name));
  }

  private static String readPropertyName(FeatureHandler handler)
      throws ReflectiveOperationException {
    Field field = ConcernContribution.class.getDeclaredField("propertyName");
    field.setAccessible(true);

    return (String) field.get(handler);
  }
}

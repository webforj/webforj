package com.webforj.devtools.craftforj.inspector.source.generator;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import com.github.javaparser.ast.expr.FieldAccessExpr;
import com.webforj.devtools.craftforj.inspector.model.FeatureProperty;
import com.webforj.devtools.craftforj.inspector.source.generator.SourceGenerator.GeneratorContext;
import com.webforj.devtools.craftforj.source.SourceModificationException;
import com.webforj.devtools.craftforj.source.model.SourceChange;
import java.util.stream.Stream;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.MethodSource;

class EnumSourceGeneratorTest {

  private final SourceGenerator generator = new EnumSourceGenerator();

  private GeneratorContext ctx(String methodName, Object value) {
    FeatureProperty prop =
        FeatureProperty.builder("Theme", "HasTheme").enumOf(TestTheme.class).value(value).build();
    return new GeneratorContext(methodName, prop);
  }

  @Test
  void shouldGenerateFieldAccessForEnumValue() {
    String fqn = TestTheme.class.getName() + ".PRIMARY";
    SourceChange change = generator.generate(ctx("setTheme", fqn));

    assertEquals("setTheme", change.getMethodName());
    assertTrue(change.getArgument() instanceof FieldAccessExpr);
    assertEquals("TestTheme.PRIMARY", change.getArgument().toString());
    assertEquals(1, change.getImports().size());
    assertTrue(change.getImports().get(0).contains("TestTheme"));
  }

  @ParameterizedTest
  @MethodSource("getInvalidValues")
  void shouldThrowForInvalidValue(String value) {
    var context = ctx("setTheme", value);
    assertThrows(SourceModificationException.class, () -> {
      generator.generate(context);
    });
  }

  @Test
  void shouldUseDotsNotDollarsForNestedClassImports() {
    // TestTheme is a nested class, so Class.getName() returns with $
    // but imports must use . for nested classes
    String fqn = TestTheme.class.getCanonicalName() + ".PRIMARY";
    SourceChange change = generator.generate(ctx("setTheme", fqn));

    // Verify import uses dots, not dollars
    String importName = change.getImports().get(0);
    assertTrue(importName.contains(".TestTheme"), "Import should use dots for nested classes");
    assertTrue(!importName.contains("$"), "Import should not contain $ for nested classes");
    assertEquals(TestTheme.class.getCanonicalName(), importName);
  }

  private static Stream<String> getInvalidValues() {
    return Stream.of("", null, "PRIMARY", "com.nonexistent.Theme.PRIMARY",
        "java.lang.String.PRIMARY", TestTheme.class.getName() + ".NONEXISTENT");
  }

  enum TestTheme {
    PRIMARY, SECONDARY, DANGER
  }
}

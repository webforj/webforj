package com.webforj.devtools.craftforj.source.strategy;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

import com.github.javaparser.StaticJavaParser;
import com.github.javaparser.ast.CompilationUnit;
import com.github.javaparser.ast.expr.StringLiteralExpr;
import com.webforj.devtools.craftforj.source.model.ModificationContext;
import com.webforj.devtools.craftforj.source.model.SourceChange;
import com.webforj.devtools.craftforj.source.model.TargetContext;
import java.util.List;
import java.util.stream.Stream;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.MethodSource;

class BoundComponentStrategyTest {

  private BoundComponentStrategy strategy;

  @BeforeEach
  void setUp() {
    strategy = new BoundComponentStrategy();
  }

  @ParameterizedTest
  @MethodSource("getHandleCases")
  void shouldHandleOnlyCompositesUsingGetBoundComponent(String code, int line, String type,
      boolean expected) {
    CompilationUnit cu = StaticJavaParser.parse(code);

    boolean canHandle = strategy.canHandle(cu, new TargetContext(line, type));

    assertEquals(expected, canHandle);
  }

  @Test
  void shouldAddSetterUsingGetBoundComponent() {
    String code = """
        class DrawerHeader extends Composite<FlexLayout> {
          public DrawerHeader() {
            getBoundComponent().setDirection(FlexDirection.COLUMN);
          }
        }
        """;
    CompilationUnit cu = StaticJavaParser.parse(code);
    SourceChange change =
        SourceChange.builder().methodCall("setText", new StringLiteralExpr("Hello")).build();
    TargetContext target = new TargetContext(2, "FlexLayout");

    strategy.apply(cu, new ModificationContext(target, null, List.of(change)));

    String result = cu.toString();
    assertTrue(result.contains("getBoundComponent().setText"));
    assertTrue(result.contains("\"Hello\""));
  }

  @Test
  void shouldUpdateExistingGetBoundComponentCall() {
    String code = """
        class DrawerHeader extends Composite<FlexLayout> {
          public DrawerHeader() {
            getBoundComponent().setText("Old");
          }
        }
        """;
    CompilationUnit cu = StaticJavaParser.parse(code);
    SourceChange change =
        SourceChange.builder().methodCall("setText", new StringLiteralExpr("New")).build();
    TargetContext target = new TargetContext(2, "FlexLayout");

    strategy.apply(cu, new ModificationContext(target, null, List.of(change)));

    String result = cu.toString();
    assertTrue(result.contains("\"New\""));
    assertFalse(result.contains("\"Old\""));
  }

  @Test
  void shouldAddSetterAfterExistingGetBoundComponentCalls() {
    String code = """
        class DrawerHeader extends Composite<FlexLayout> {
          public DrawerHeader() {
            getBoundComponent().setDirection(FlexDirection.COLUMN);
            getBoundComponent().setSpacing("0px");
          }
        }
        """;
    CompilationUnit cu = StaticJavaParser.parse(code);
    SourceChange change =
        SourceChange.builder().methodCall("setText", new StringLiteralExpr("Hello")).build();
    TargetContext target = new TargetContext(2, "FlexLayout");

    strategy.apply(cu, new ModificationContext(target, null, List.of(change)));

    String result = cu.toString();
    assertTrue(result.contains("getBoundComponent().setText"));

    int setSpacingIndex = result.indexOf("setSpacing");
    int setTextIndex = result.indexOf("setText");
    assertTrue(setTextIndex > setSpacingIndex);
  }

  @Test
  void shouldAddSetterToEmptyConstructor() {
    String code = """
        class DrawerHeader extends Composite<FlexLayout> {
          DrawerHeader() {
          }
        }
        """;
    CompilationUnit cu = StaticJavaParser.parse(code);
    SourceChange change = SourceChange.builder()
        .methodCall("setVisible", new com.github.javaparser.ast.expr.BooleanLiteralExpr(false))
        .build();
    TargetContext target = new TargetContext(2, "FlexLayout");

    strategy.apply(cu, new ModificationContext(target, null, List.of(change)));

    String result = cu.toString();
    assertTrue(result.contains("getBoundComponent().setVisible(false)"));
  }

  @Test
  void shouldCreateConstructorIfNoneExists() {
    String code = """
        class DrawerHeader extends Composite<FlexLayout> {
        }
        """;
    CompilationUnit cu = StaticJavaParser.parse(code);
    SourceChange change =
        SourceChange.builder().methodCall("setText", new StringLiteralExpr("Hello")).build();
    TargetContext target = new TargetContext(1, "FlexLayout");

    strategy.apply(cu, new ModificationContext(target, null, List.of(change)));

    String result = cu.toString();
    assertTrue(result.contains("DrawerHeader()"));
    assertTrue(result.contains("getBoundComponent().setText"));
  }

  @Test
  void shouldHandleCompositeClassForBoundComponentLine() {
    String code = """
        class TableView extends Composite<Div> {
          public TableView() {
            Table table = new Table();
            getBoundComponent().add(table);
          }
        }
        """;
    CompilationUnit cu = StaticJavaParser.parse(code);

    boolean canHandleLine4 = strategy.canHandle(cu, new TargetContext(4, "Div"));
    assertTrue(canHandleLine4);
  }

  private static Stream<Arguments> getHandleCases() {
    return Stream.of(Arguments.of("""
        class DrawerHeader extends Composite<FlexLayout> {
          public DrawerHeader() {
            getBoundComponent().setDirection(FlexDirection.COLUMN);
          }
        }
        """, 2, "FlexLayout", true), Arguments.of("""
        class Test {
          void method() {
            Button button = new Button();
          }
        }
        """, 3, "Button", false), Arguments.of("""
        class DrawerHeader extends Composite<FlexLayout> {
          private FlexLayout self = getBoundComponent();

          public DrawerHeader() {
            self.setDirection(FlexDirection.COLUMN);
          }
        }
        """, 2, "FlexLayout", false), Arguments.of("""
        class DrawerHeader extends Composite<FlexLayout> {
        }
        """, 1, "FlexLayout", true), Arguments.of("""
        class DrawerHeader extends Composite<FlexLayout> {
          DrawerHeader() {
          }
        }
        """, 2, "FlexLayout", true));
  }
}

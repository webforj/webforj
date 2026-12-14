package com.webforj.devtools.craftforj.inspector.source;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import com.github.javaparser.StaticJavaParser;
import com.github.javaparser.ast.CompilationUnit;
import com.webforj.devtools.craftforj.source.SourceModificationException;
import com.webforj.devtools.craftforj.source.model.TargetContext;
import java.util.List;
import java.util.stream.Stream;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.MethodSource;

@DisplayName("IconExpressionRewriter")
class IconExpressionRewriterTest {

  @Test
  @DisplayName("replaces a factory call passed as method argument")
  void shouldReplaceFactoryCallInMethodArgument() {
    String code = """
        class MyView {
          void init() {
            btn.setPrefixComponent(FeatherIcon.BELL.create());
          }
        }
        """;
    CompilationUnit cu = StaticJavaParser.parse(code);

    List<String> imports =
        IconExpressionRewriter.rewrite(cu, new TargetContext(3, "Icon"), "tabler:home");

    assertTrue(cu.toString().contains("btn.setPrefixComponent(TablerIcon.create(\"home\"))"));
    assertEquals(List.of("com.webforj.component.icons." + "TablerIcon"), imports);
  }

  @Test
  @DisplayName("replaces a factory call passed as constructor argument")
  void shouldReplaceFactoryCallInConstructorArgument() {
    String code = """
        class MyView {
          void init() {
            addItem(new AppNavItem("Inbox", InboxView.class, TablerIcon.create("inbox")));
          }
        }
        """;
    CompilationUnit cu = StaticJavaParser.parse(code);

    IconExpressionRewriter.rewrite(cu, new TargetContext(3, "Icon"), "feather:bell");

    assertTrue(cu.toString()
        .contains("new AppNavItem(\"Inbox\", InboxView.class, FeatherIcon.BELL.create())"));
  }

  @Test
  @DisplayName("preserves chained calls after the factory call")
  void shouldPreserveChainedCalls() {
    String code = """
        class MyView {
          void init() {
            Icon icon = TablerIcon.create("bell").setTheme(Theme.DANGER);
          }
        }
        """;
    CompilationUnit cu = StaticJavaParser.parse(code);

    IconExpressionRewriter.rewrite(cu, new TargetContext(3, "Icon"), "dwc:calendar");

    assertTrue(cu.toString().contains("DwcIcon.CALENDAR.create().setTheme(Theme.DANGER)"));
  }

  @Test
  @DisplayName("replaces a factory call in a field declaration")
  void shouldReplaceFactoryCallInField() {
    String code = """
        class MyView {
          private final Icon icon = TablerIcon.create("home");
        }
        """;
    CompilationUnit cu = StaticJavaParser.parse(code);

    IconExpressionRewriter.rewrite(cu, new TargetContext(2, "Icon"), "feather:bell");

    assertTrue(cu.toString().contains("private final Icon icon = FeatherIcon.BELL.create();"));
  }

  @Test
  @DisplayName("rewrites name and pool literals of an Icon creation")
  void shouldRewriteIconCreationLiterals() {
    String code = """
        class MyView {
          void init() {
            add(new Icon("home", "tabler"));
          }
        }
        """;
    CompilationUnit cu = StaticJavaParser.parse(code);

    List<String> imports =
        IconExpressionRewriter.rewrite(cu, new TargetContext(3, "Icon"), "feather:bell");

    assertTrue(cu.toString().contains("add(new Icon(\"bell\", \"feather\"))"));
    assertEquals(List.of(), imports);
  }

  @Test
  @DisplayName("keeps the IconButton constructor and rewrites its literals")
  void shouldRewriteIconButtonCreationLiterals() {
    String code = """
        class MyView {
          void init() {
            add(new IconButton("menu-2", "tabler"));
          }
        }
        """;
    CompilationUnit cu = StaticJavaParser.parse(code);

    IconExpressionRewriter.rewrite(cu, new TargetContext(3, "IconButton"), "feather:bell");

    assertTrue(cu.toString().contains("add(new IconButton(\"bell\", \"feather\"))"));
  }

  @Test
  @DisplayName("targets the inner factory call when a creation wraps it")
  void shouldPreferInnerFactoryCall() {
    String code = """
        class MyView {
          void init() {
            add(new IconButton(TablerIcon.create("menu-2")));
          }
        }
        """;
    CompilationUnit cu = StaticJavaParser.parse(code);

    IconExpressionRewriter.rewrite(cu, new TargetContext(3, "IconButton"), "feather:bell");

    assertTrue(cu.toString().contains("add(new IconButton(FeatherIcon.BELL.create()))"));
  }

  @ParameterizedTest(name = "{0}")
  @MethodSource("getUnrewritableSources")
  @DisplayName("fails when the line holds no single rewritable icon expression")
  void shouldFailOnUnrewritableLine(String message, String code, String componentType) {
    CompilationUnit cu = StaticJavaParser.parse(code);
    TargetContext target = new TargetContext(3, componentType);

    SourceModificationException e = assertThrows(SourceModificationException.class,
        () -> IconExpressionRewriter.rewrite(cu, target, "feather:bell"));

    assertTrue(e.getMessage().contains(message));
  }

  private static Stream<Arguments> getUnrewritableSources() {
    return Stream.of(Arguments.of("Multiple icon expressions", """
        class MyView {
          void init() {
            add(TablerIcon.create("a"), TablerIcon.create("b"));
          }
        }
        """, "Icon"), Arguments.of("No icon expression", """
        class MyView {
          void init() {
            btn.setText("Hello");
          }
        }
        """, "Icon"), Arguments.of("Cannot rewrite icon creation", """
        class MyView {
          void init(Icon existing) {
            add(new IconButton(existing));
          }
        }
        """, "IconButton"));
  }
}

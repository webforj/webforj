package com.webforj.rewrite.v26;

import static org.openrewrite.java.Assertions.java;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.openrewrite.test.RecipeSpec;
import org.openrewrite.test.RewriteTest;

@SuppressWarnings("java:S2699")
class UpgradeWebforjDialogTest implements RewriteTest {

  @Override
  public void defaults(RecipeSpec spec) {
    spec.recipeFromResources("com.webforj.rewrite.v26.UpgradeWebforjDialog");
  }

  @Test
  void shouldRenameCloseableMethodsOfDialog() {
    rewriteRun(java("""
        import com.webforj.component.dialog.Dialog;

        class MyView {
          private Dialog dialog = new Dialog().setCloseable(false).setMoveable(true);

          void toggle() {
            dialog.setCloseable(!dialog.isCloseable());
          }
        }
        """, """
        import com.webforj.component.dialog.Dialog;

        class MyView {
          private Dialog dialog = new Dialog().setClosable(false).setMoveable(true);

          void toggle() {
            dialog.setClosable(!dialog.isClosable());
          }
        }
        """));
  }

  @Test
  void shouldRenameOverriddenCloseableMethodsInDialogSubclass() {
    rewriteRun(java("""
        import com.webforj.component.dialog.Dialog;

        class MyDialog extends Dialog {
          @Override
          public Dialog setCloseable(boolean closeable) {
            return super.setCloseable(closeable);
          }

          @Override
          public boolean isCloseable() {
            return super.isCloseable();
          }
        }
        """, """
        import com.webforj.component.dialog.Dialog;

        class MyDialog extends Dialog {
          @Override
          public Dialog setClosable(boolean closeable) {
            return super.setClosable(closeable);
          }

          @Override
          public boolean isClosable() {
            return super.isClosable();
          }
        }
        """));
  }

  @Test
  void shouldIgnoreCloseableMethodsOfOtherTypes() {
    rewriteRun(java("""
        class MyPanel {
          private boolean closeable;

          void setCloseable(boolean closeable) {
            this.closeable = closeable;
          }

          boolean isCloseable() {
            return closeable;
          }

          void toggle() {
            setCloseable(!isCloseable());
          }
        }
        """));
  }

  @ParameterizedTest
  @ValueSource(strings = {"UpgradeWebforj_26_10", "UpgradeWebforjSpring_26_10"})
  void shouldRenameCloseableMethodsWhenUpgradingTo2610(String recipe) {
    rewriteRun(spec -> spec.recipeFromResources("com.webforj.rewrite.v26." + recipe), java("""
        import com.webforj.component.dialog.Dialog;

        class MyView {
          private Dialog dialog = new Dialog().setCloseable(false);
        }
        """, """
        import com.webforj.component.dialog.Dialog;

        class MyView {
          private Dialog dialog = new Dialog().setClosable(false);
        }
        """));
  }
}

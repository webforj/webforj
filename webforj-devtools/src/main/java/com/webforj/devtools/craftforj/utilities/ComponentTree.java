package com.webforj.devtools.craftforj.utilities;

import com.basis.bbj.proxies.sysgui.BBjTopLevelWindow;
import com.basis.startup.type.BBjException;
import com.basis.startup.type.BBjVector;
import com.webforj.Environment;
import com.webforj.component.Component;
import com.webforj.component.ComponentUtil;
import com.webforj.component.Composite;
import com.webforj.component.window.Window;
import com.webforj.concern.HasComponents;
import com.webforj.concern.HasPrefix;
import com.webforj.concern.HasSuffix;
import java.util.ArrayList;
import java.util.Collections;
import java.util.IdentityHashMap;
import java.util.List;
import java.util.Set;

/**
 * Walks the components the application shows.
 *
 * @author Hyyan Abo Fakher
 * @since 26.03
 */
public final class ComponentTree {

  private static final System.Logger LOGGER = System.getLogger(ComponentTree.class.getName());

  private ComponentTree() {}

  /**
   * Finds the top level windows of the application.
   *
   * <p>
   * A frame is one kind of top level window. An application may create others, and their components
   * are part of the application as much as those of a frame.
   * </p>
   *
   * @return every top level window that belongs to a webforJ window
   *
   * @since 26.10
   */
  public static List<Window> findWindows() {
    List<Window> found = new ArrayList<>();
    try {
      BBjVector windows = Environment.getCurrent().getSysGui().getWindows();
      for (int i = 0; i < windows.size(); i++) {
        if (windows.get(i) instanceof BBjTopLevelWindow topLevelWindow
            && topLevelWindow.getUserData() instanceof Window window) {
          found.add(window);
        }
      }
    } catch (BBjException e) {
      LOGGER.log(System.Logger.Level.WARNING, "Could not read the windows of the application", e);
    }

    return found;
  }

  /**
   * Finds every component of the application.
   *
   * @return the components of every top level window that are not destroyed, a parent before what
   *         it holds
   */
  public static List<Component> findAll() {
    List<Component> found = new ArrayList<>();
    Set<Component> seen = Collections.newSetFromMap(new IdentityHashMap<>());
    for (Window window : findWindows()) {
      collect(window, seen, found);
    }

    return found;
  }

  /**
   * Finds every component a component holds.
   *
   * @param component the component to look below
   *
   * @return the components below it that are not destroyed, a parent before what it holds, the
   *         component itself left out
   */
  public static List<Component> findBelow(Component component) {
    List<Component> found = new ArrayList<>();
    collect(component, Collections.newSetFromMap(new IdentityHashMap<>()), found);

    return found.subList(1, found.size());
  }

  private static void collect(Component component, Set<Component> seen, List<Component> found) {
    // A view that was built again leaves its destroyed components behind in what held them, they
    // are no part of the application any more
    if (component == null || component.isDestroyed() || !seen.add(component)) {
      return;
    }

    found.add(component);
    if (component instanceof Composite<?>) {
      collect(getBoundComponent(component), seen, found);
    }

    if (component instanceof HasComponents container) {
      for (Component child : container.getComponents()) {
        collect(child, seen, found);
      }
    }
    if (component instanceof HasPrefix<?> prefixed) {
      collect(prefixed.getPrefixComponent(), seen, found);
    }
    if (component instanceof HasSuffix<?> suffixed) {
      collect(suffixed.getSuffixComponent(), seen, found);
    }
  }

  private static Component getBoundComponent(Component composite) {
    try {
      return ComponentUtil.getBoundComponent(composite);
    } catch (RuntimeException e) {
      // A composite that cannot hand out its component holds nothing the walk could reach
      return null;
    }
  }
}

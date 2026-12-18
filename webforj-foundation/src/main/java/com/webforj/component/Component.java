package com.webforj.component;

import com.webforj.Environment;
import com.webforj.PendingResult;
import com.webforj.bridge.ComponentAccessor;
import com.webforj.component.ComponentLifecycleObserver.LifecycleEvent;
import com.webforj.component.window.Window;
import com.webforj.i18n.LocaleObserver;
import com.webforj.i18n.LocaleObserverRegistry;
import java.util.ArrayList;
import java.util.EventObject;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.ServiceLoader;
import java.util.UUID;

/**
 * The {@code Component} class serves as the foundation for all components within the engine.
 *
 * <p>
 * Subclasses of this class are expected to provide implementations for the {@code onCreate} and
 * {@code onDestroy} methods to define component-specific behavior.
 * </p>
 *
 * <p>
 * This class allows components to generate unique IDs, manage user-specific data, and handle their
 * lifecycle states.
 * </p>
 *
 * @author Hyyan Abo Fakher
 * @since 23.05
 */
public abstract class Component {
  // created on first use: most components never get user data or a pending attach result. A
  // component inside a container gets one lifecycle observer from the container's registry, so
  // the first observer is kept as it is and the list is created only for the ones after it
  private Map<Object, Object> userData = null;
  private ComponentLifecycleObserver firstLifecycleObserver = null;
  private List<ComponentLifecycleObserver> lifecycleObservers = null;
  private String uuid = "";
  private String name = "";
  private int bbjId = -1;
  private boolean attached = false;
  private boolean destroyed = false;
  private Window window;
  private Component parentComponent;
  private List<PendingResult<Component>> whenAttachedResults = null;

  static {
    ComponentAccessor.setDefault(new ComponentAccessorImpl());
  }

  /**
   * Creates a new component instance.
   */
  protected Component() {
    Environment env = Environment.getCurrent();
    if (env != null && env.isDebug()) {
      ComponentSourceRegistry.register(this);
    }
  }

  /**
   * Retrieves a unique component ID generated on the server.
   *
   * <p>
   * Each component receives a distinct ID upon initialization, serving as its server-side
   * identifier.
   * </p>
   *
   * @return The component ID as a String.
   */
  public final String getComponentId() {
    if (isDestroyed()) {
      return null;
    }

    if (uuid.equals("")) {
      uuid = UUID.randomUUID().toString();
    }

    return uuid;
  }

  /**
   * Retrieves the ID of the component's client-side counterpart.
   *
   * <p>
   * If the component has a client-side counterpart, this method returns the ID of that component on
   * the client side. If the component does not have a client-side counterpart, this method returns
   * {@code null}.
   * </p>
   *
   * @return The ID of the component's client-side counterpart.
   * @since 23.06
   */
  public String getClientComponentId() {
    return null;
  }

  /**
   * Sets the name of the component.
   *
   * <p>
   * Sets the name of the component to the specified string. The component may use this name to for
   * accessibility purposes.
   * </p>
   *
   * @param name the string that is to be this component's name
   *
   * @return The component itself
   */
  public Component setName(String name) {
    this.name = name;
    return this;
  }

  /**
   * Retrieves the name of the component.
   *
   * <p>
   * Returns the name of this component. The default name is an empty string.
   * </p>
   *
   * @return The name of the component
   */
  public String getName() {
    return this.name;
  }

  /**
   * Sets the BBj control ID for this component.
   *
   * <p>
   * The ID must be set before the component is added to a window. Once the component is attached,
   * the ID cannot be changed.
   * </p>
   *
   * @param bbjId the BBj control ID to set, must be non-negative
   *
   * @return the component itself
   * @throws IllegalStateException if the component is already attached
   * @throws IllegalArgumentException if the ID is negative
   */
  public Component setBBjId(int bbjId) {
    if (isAttached()) {
      throw new IllegalStateException("Cannot set BBj ID after the component is attached");
    }

    if (bbjId < 0) {
      throw new IllegalArgumentException("BBj ID must be non-negative, got: " + bbjId);
    }

    this.bbjId = bbjId;
    return this;
  }

  /**
   * Gets the BBj control ID for this component.
   *
   * @return the BBj control ID, or {@code -1} if not set
   */
  public int getBBjId() {
    return bbjId;
  }

  /**
   * Allows users to include additional information within the component.
   *
   * <p>
   * Added information is available only on the server side of the component and is not sent to the
   * client.
   * </p>
   *
   * @param key Key of the data
   * @param data Desired piece of information
   *
   * @return The component itself
   */
  public Component setUserData(Object key, Object data) {
    if (userData == null) {
      userData = new HashMap<>();
    }

    userData.put(key, data);
    return this;
  }

  /**
   * Retrieves user-included information from the component.
   *
   * @param key Key of the data
   * @return Desired piece of user data
   */
  public Object getUserData(Object key) {
    return userData == null ? null : userData.get(key);
  }

  /**
   * Destroys the component and removes it from the panel.
   *
   * <p>
   * If the component is already destroyed, this method does nothing and returns immediately.
   * </p>
   */
  public final void destroy() {
    if (isDestroyed()) {
      return;
    }

    this.userData = null;
    this.uuid = "";
    this.attached = false;
    this.destroyed = true;
    this.window = null;
    this.parentComponent = null;
    this.onDestroy();

    if (this instanceof LocaleObserver observer) {
      LocaleObserverRegistry.getCurrent().unregister(observer);
    }

    notifyLifecycleObservers(LifecycleEvent.DESTROY);

    fireGlobalLifecycleEvent(LifecycleEvent.DESTROY);
  }

  /**
   * Checks whether the component is destroyed.
   *
   * @return True if the component is destroyed, false otherwise
   */
  public boolean isDestroyed() {
    return this.destroyed;
  }

  /**
   * Checks whether the component is attached to a window.
   *
   * @return True if the component is attached to a window, false otherwise
   */
  public boolean isAttached() {
    return this.attached;
  }

  /**
   * Retrieves the window instance to which this component is attached.
   *
   * <p>
   * This method's result is only available after the component has been created and added to a
   * window. If the component has not been added to a window, this method returns null.
   * </p>
   *
   * @return The window instance to which this component is attached.
   */
  public Window getWindow() {
    return this.window;
  }

  /**
   * Retrieves the owner component to which this component belongs.
   *
   * <p>
   * The owner is the component that contains this component in its hierarchy. This is different
   * from the window, which is the root container. A component can have an owner without being
   * attached to a window yet.
   * </p>
   *
   * @return The owner component, or {@code null} if this component has no owner.
   * @since 25.11
   */
  public Component getOwner() {
    return this.parentComponent;
  }

  /**
   * Sets the owner component to which this component belongs.
   *
   * <p>
   * This method is intended for internal use by the component registry and should not be called
   * directly by the API user.
   * </p>
   *
   * @param owner The owner component.
   */
  void setOwner(Component owner) {
    this.parentComponent = owner;
  }

  /**
   * Adds a listener to receive notifications about lifecycle events of the component.
   *
   * @param observer The listener to add
   */
  public void addLifecycleObserver(ComponentLifecycleObserver observer) {
    if (firstLifecycleObserver == null && lifecycleObservers == null) {
      firstLifecycleObserver = observer;
      return;
    }

    if (lifecycleObservers == null) {
      lifecycleObservers = new ArrayList<>(1);
    }

    lifecycleObservers.add(observer);
  }

  /**
   * Removes a listener from receiving notifications about lifecycle events of the component.
   *
   * @param observer The listener to remove
   */
  public void removeLifecycleObserver(ComponentLifecycleObserver observer) {
    if (firstLifecycleObserver != null && firstLifecycleObserver.equals(observer)) {
      firstLifecycleObserver = null;
    } else if (lifecycleObservers != null) {
      lifecycleObservers.remove(observer);
    }
  }

  /**
   * Returns a {@link PendingResult} that completes when the named component is attached in the DOM.
   *
   * @return A {@link PendingResult} that completes when a component becomes attached. If a
   *         component has already been attached, the PendingResult will immediately complete.
   *
   * @since 23.06
   */
  public PendingResult<Component> whenAttached() {
    if (isAttached()) {
      return PendingResult.completedWith(this);
    }

    PendingResult<Component> result = new PendingResult<>();
    if (whenAttachedResults == null) {
      whenAttachedResults = new ArrayList<>();
    }

    whenAttachedResults.add(result);
    return result;
  }

  /**
   * Creates the component and adds it to the given window.
   *
   * <p>
   * Note: It is the developer's responsibility to ensure that the component is added to the window.
   * </p>
   *
   * <p>
   * This method is called automatically when the window attempts to render the component and should
   * not be called directly by the API user.
   * </p>
   *
   * @param window The window to which this component is added.
   */
  protected abstract void onCreate(Window window);

  /**
   * The {@code onDestroy} method is called when a component is destroyed. It is used to clean up
   * any resources that the component might have allocated during its lifetime.
   *
   * <p>
   * For example, if the component has a timer used to update its display, the timer is stopped and
   * destroyed within the {@code onDestroy} method.
   * </p>
   *
   * <p>
   * Note: This method is called automatically when the component is destroyed and should not be
   * called directly by the API user.
   * </p>
   */
  protected abstract void onDestroy();

  /**
   * The {@code onAttach} method can be used to replay settings that the API user might have added
   * to a component before its creation and addition to a window. It allows the component to
   * incorporate any changes made to it between instantiation and its actual usage on a window.
   *
   * <p>
   * When a component is created, it is not fully functional until it is added to a window. The
   * {@code onAttach} method is called just after the component is created to ensure that any
   * changes or configurations made by the API user before adding the component are applied
   * correctly.
   * </p>
   *
   * <p>
   * For example, if the API user sets properties or attributes of the component before adding it to
   * a window, those changes should be recorded and replayed within the {@code onAttach} method.
   * This ensures that the component behaves as expected with the specified properties when
   * displayed on the window.
   * </p>
   */
  protected void onAttach() {}

  /**
   * Creates the component and adds it to the given window.
   *
   * <p>
   * This method is called by the {@link ComponentAccessorImpl} when the component is created and
   * added to a window. It should not be called directly.
   * </p>
   *
   * @param window The window to which this component is added.
   */
  protected final void create(Window window) {
    if (isDestroyed()) {
      throw new IllegalStateException("Cannot create a destroyed component");
    }

    if (isAttached()) {
      return;
    }

    this.window = window;

    onCreate(window);
    if (this instanceof LocaleObserver observer) {
      LocaleObserverRegistry.getCurrent().register(observer);
    }

    fireGlobalLifecycleEvent(LifecycleEvent.CREATE);
    notifyLifecycleObservers(LifecycleEvent.CREATE);

    this.attached = true;
    this.onAttach();
    if (whenAttachedResults != null) {
      whenAttachedResults.forEach(r -> r.complete(this));
      whenAttachedResults = null;
    }
  }

  /**
   * Delivers the given event to the listeners of this component.
   *
   * @param event the event to deliver
   *
   * @throws IllegalStateException if the component delivers no events to listeners
   *
   * @since 26.03
   */
  protected void fireComponentEvent(EventObject event) {
    throw new IllegalStateException(getClass().getSimpleName()
        + " delivers no events to listeners. Fire the event on the component its listeners are "
        + "registered on.");
  }

  /**
   * Checks whether the given id is the id of this component, without generating an id for a
   * component which does not have one yet.
   *
   * @param id the id to check
   * @return true if the component has the given id, false otherwise
   */
  boolean hasComponentId(String id) {
    return !uuid.isEmpty() && uuid.equals(id);
  }

  private void notifyLifecycleObservers(LifecycleEvent event) {
    if (firstLifecycleObserver != null) {
      firstLifecycleObserver.onComponentLifecycleEvent(this, event);
    }

    if (lifecycleObservers != null) {
      for (ComponentLifecycleObserver observer : lifecycleObservers) {
        observer.onComponentLifecycleEvent(this, event);
      }
    }
  }

  /**
   * Notifies the globally registered {@link ComponentLifecycleObserver}s of a lifecycle event. The
   * observers are discovered through the {@link ServiceLoader}, so a feature acts on every
   * component as it is created and destroyed without being added to each instance. On creation they
   * run before the per instance observers, and on destruction after them, so a global concern
   * brackets the per instance lifecycle.
   *
   * @param event the lifecycle event to deliver
   */
  private void fireGlobalLifecycleEvent(LifecycleEvent event) {
    for (ComponentLifecycleObserver observer : GlobalObservers.ALL) {
      try {
        observer.onComponentLifecycleEvent(this, event);
      } catch (RuntimeException e) {
        System.getLogger(Component.class.getName()).log(System.Logger.Level.ERROR,
            "Global component lifecycle observer " + observer.getClass().getName() + " failed", e);
      }
    }
  }

  /**
   * Lazily discovers the global {@link ComponentLifecycleObserver}s once, on first component
   * lifecycle event.
   */
  private static final class GlobalObservers {
    static final List<ComponentLifecycleObserver> ALL = discover();

    private GlobalObservers() {}

    private static List<ComponentLifecycleObserver> discover() {
      List<ComponentLifecycleObserver> observers = new ArrayList<>();
      ServiceLoader.load(ComponentLifecycleObserver.class, Component.class.getClassLoader())
          .forEach(observers::add);

      return List.copyOf(observers);
    }
  }
}

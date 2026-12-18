package com.webforj.dispatcher;

import java.util.Collections;
import java.util.EventObject;
import java.util.List;
import java.util.Objects;
import java.util.concurrent.ConcurrentLinkedQueue;
import java.util.function.BiPredicate;

/**
 * The EventDispatcher is a minimalistic event manager that can be used to dispatch events to
 * listeners.
 *
 * @author Hyyan Abo Fakher
 * @since 23.06
 */
public class EventDispatcher {

  /**
   * The locks of all dispatchers. A dispatcher uses the one that its identity selects.
   */
  private static final Object[] LOCKS = createLocks(64);

  /**
   * The first event class that got a listener.
   */
  private volatile Class<?> firstEventClass;

  /**
   * The listeners of the first event class, a single listener or a {@link ListenerQueue}.
   */
  private volatile Object firstListeners;

  /**
   * The further event classes, each one followed by its listeners.
   */
  private volatile Object[] moreListeners;

  /**
   * Adds an event listener and returns a ListenerRegistration object containing information about
   * the listener and event type.
   *
   * @param <T> the generic type
   * @param eventClass the event class
   * @param listener the listener
   *
   * @return a ListenerRegistration object
   */
  public <T extends EventObject> ListenerRegistration<T> addListener(Class<? super T> eventClass,
      EventListener<T> listener) {
    synchronized (getLock()) {
      Object current = findListeners(eventClass);
      if (current instanceof ListenerQueue queue) {
        queue.add(listener);
      } else if (current == null && listener != null) {
        setListeners(eventClass, listener);
      } else {
        ListenerQueue queue = new ListenerQueue();
        if (current != null) {
          queue.add((EventListener<?>) current);
        }

        queue.add(listener);
        setListeners(eventClass, queue);
      }
    }

    return new ListenerRegistration<>(this, eventClass, listener);
  }

  /**
   * Removes an event listener.
   *
   * @param <T> the generic type
   * @param eventClass the event class
   * @param listener the listener
   */
  public <T extends EventObject> void removeListener(Class<? super T> eventClass,
      EventListener<T> listener) {
    while (true) {
      Object current = findListeners(eventClass);
      if (current instanceof ListenerQueue queue) {
        queue.remove(listener);
        return;
      }

      if (current == null || listener == null || !listener.equals(current)) {
        return;
      }

      synchronized (getLock()) {
        if (findListeners(eventClass) == current) {
          setListeners(eventClass, null);
          return;
        }
      }
    }
  }

  /**
   * Removes all event listeners of a given type.
   *
   * @param <T> the generic type
   * @param eventClass the event class for which listeners should be removed
   */
  public <T extends EventObject> void removeAllListeners(Class<? super T> eventClass) {
    synchronized (getLock()) {
      setListeners(eventClass, null);
    }
  }

  /**
   * Removes all listeners.
   */
  public void removeAllListeners() {
    synchronized (getLock()) {
      firstListeners = null;
      moreListeners = null;
    }
  }

  /**
   * Checks if a listener is registered for a specific event class.
   *
   * @param <T> the generic type
   * @param eventClass the event class
   * @param listener the listener
   * @return true if the listener is registered, false otherwise
   */
  public <T extends EventObject> boolean hasListener(Class<? super T> eventClass,
      EventListener<T> listener) {
    Object current = findListeners(eventClass);
    if (current instanceof ListenerQueue queue) {
      return queue.contains(listener);
    }

    return current != null && listener != null && listener.equals(current);
  }

  /**
   * Checks if there are any listeners registered for a specific event class.
   *
   * @param <T> the generic type
   * @param eventClass the event class
   * @return true if there are listeners registered, false otherwise
   */
  public <T extends EventObject> boolean hasListener(Class<? super T> eventClass) {
    Object current = findListeners(eventClass);
    if (current instanceof ListenerQueue queue) {
      return !queue.isEmpty();
    }

    return current != null;
  }

  /**
   * Gets the listeners for the given event class.
   *
   * @param <T> the generic type
   * @param eventClass the event class
   *
   * @return the listeners
   */
  @SuppressWarnings("unchecked")
  public <T extends EventObject> List<EventListener<T>> getListeners(Class<? super T> eventClass) {
    Object current = findListeners(eventClass);

    if (current == null) {
      return Collections.emptyList();
    } else if (current instanceof ListenerQueue queue) {
      List<EventListener<T>> typedList =
          queue.stream().map(listener -> (EventListener<T>) listener).toList();
      return Collections.unmodifiableList(typedList);
    } else {
      return Collections.singletonList((EventListener<T>) current);
    }
  }

  /**
   * Gets the listeners count for the given event class.
   *
   * @param eventClass the event class
   * @return the listeners count
   */
  public int getCount(Class<?> eventClass) {
    Object current = findListeners(eventClass);
    if (current instanceof ListenerQueue queue) {
      return queue.size();
    }

    return current != null ? 1 : 0;
  }

  /**
   * Dispatches event with a custom filter that accepts both the listener and the event.
   *
   * @param <T> the generic type
   * @param event the event
   * @param filter a filter that accepts both the listener and the event
   */
  public <T extends EventObject> void dispatchEvent(T event,
      BiPredicate<EventListener<T>, T> filter) {
    Object current = findListeners(event.getClass());

    if (current instanceof ListenerQueue queue) {
      for (EventListener<?> listener : queue) {
        fireEvent(listener, event, filter);
      }
    } else if (current != null) {
      fireEvent((EventListener<?>) current, event, filter);
    }
  }

  /**
   * Dispatches event.
   *
   * @param <T> the generic type
   * @param event the event
   */
  public <T extends EventObject> void dispatchEvent(T event) {
    dispatchEvent(event, (listener, e) -> true);
  }

  @SuppressWarnings("unchecked")
  private <T extends EventObject> void fireEvent(EventListener<?> listener, T event,
      BiPredicate<EventListener<T>, T> filter) {
    EventListener<T> l;
    try {
      l = (EventListener<T>) listener;
    } catch (ClassCastException e) {
      throw new IllegalStateException(
          "Listener " + listener + " is not compatible with event " + event, e);
    }

    if (filter.test(l, event)) {
      l.onEvent(event);
    }
  }

  /**
   * Finds the listeners of an event class.
   *
   * @param eventClass the event class
   *
   * @return null for none, the listener when there is one, a {@link ListenerQueue} for more
   */
  private Object findListeners(Class<?> eventClass) {
    Objects.requireNonNull(eventClass, "The event class cannot be null");

    if (firstEventClass == eventClass) {
      return firstListeners;
    }

    Object[] more = moreListeners;
    if (more != null) {
      for (int i = 0; i < more.length; i += 2) {
        if (more[i] == eventClass) {
          return more[i + 1];
        }
      }
    }

    return null;
  }

  /**
   * Sets the listeners of an event class. The caller holds the lock of the dispatcher.
   *
   * @param eventClass the event class
   * @param value null for none, the listener when there is one, a {@link ListenerQueue} for more
   */
  private void setListeners(Class<?> eventClass, Object value) {
    Objects.requireNonNull(eventClass, "The event class cannot be null");

    if (firstEventClass == eventClass) {
      firstListeners = value;
      return;
    }

    Object[] more = moreListeners;
    int length = more == null ? 0 : more.length;
    for (int i = 0; i < length; i += 2) {
      if (more[i] == eventClass) {
        if (value != null) {
          Object[] updated = more.clone();
          updated[i + 1] = value;
          moreListeners = updated;
        } else if (length == 2) {
          moreListeners = null;
        } else {
          Object[] updated = new Object[length - 2];
          System.arraycopy(more, 0, updated, 0, i);
          System.arraycopy(more, i + 2, updated, i, length - i - 2);
          moreListeners = updated;
        }

        return;
      }
    }

    if (value == null) {
      return;
    }

    if (firstEventClass == null) {
      firstListeners = value;
      firstEventClass = eventClass;
      return;
    }

    Object[] updated = new Object[length + 2];
    if (more != null) {
      System.arraycopy(more, 0, updated, 0, length);
    }

    updated[length] = eventClass;
    updated[length + 1] = value;
    moreListeners = updated;
  }

  private Object getLock() {
    return LOCKS[System.identityHashCode(this) & (LOCKS.length - 1)];
  }

  private static Object[] createLocks(int count) {
    Object[] locks = new Object[count];
    for (int i = 0; i < count; i++) {
      locks[i] = new Object();
    }

    return locks;
  }

  /**
   * The listeners of an event class that has more than one listener.
   *
   * @author Hyyan Abo Fakher
   * @since 26.10
   */
  private static final class ListenerQueue extends ConcurrentLinkedQueue<EventListener<?>> {
    private static final long serialVersionUID = 1L;
  }
}

package com.webforj.component;

import com.webforj.component.event.BlurEvent;
import com.webforj.component.event.FocusEvent;
import com.webforj.concern.HasEnablement;
import com.webforj.concern.HasFocus;
import com.webforj.concern.HasFocusStatus;
import com.webforj.dispatcher.EventListener;
import com.webforj.dispatcher.ListenerRegistration;

/**
 * An abstract class for typed DWC components that can receive focus and trigger focus-related
 * events.
 *
 * <p>
 * <strong>Important:</strong> Same inheritance rules of {@link DwcComponent} apply to this class.
 * </p>
 *
 * @param <T> The type of the component itself, allowing for fluent method chaining.
 *
 * @see DwcComponent
 *
 * @author Hyyan Abo Fakher
 * @since 23.05
 */
public abstract class DwcFocusableComponent<T extends DwcFocusableComponent<T>>
    extends DwcComponent<T> implements HasFocus<T>, HasEnablement<T> {
  // created on first use: most components never change their focus or enabled state
  private DwcFocusableMixin<T> focusMixin = null;

  /**
   * {@inheritDoc}
   */
  @Override
  public T setEnabled(boolean enabled) {
    return getFocusMixin().setEnabled(enabled);
  }

  /**
   * {@inheritDoc}
   */
  @Override
  public boolean isEnabled() {
    // a component which is not created yet and never had its state changed is enabled
    if (focusMixin == null && getControl() == null) {
      return true;
    }

    return getFocusMixin().isEnabled();
  }

  /**
   * {@inheritDoc}
   */
  @Override
  public T setFocusable(boolean focusable) {
    return getFocusMixin().setFocusable(focusable);
  }

  /**
   * {@inheritDoc}
   */
  @Override
  public boolean isFocusable() {
    return focusMixin == null || focusMixin.isFocusable();
  }

  /**
   * {@inheritDoc}
   */
  @Override
  public T focus() {
    return getFocusMixin().focus();
  }

  /**
   * {@inheritDoc}
   */
  @Override
  public ListenerRegistration<FocusEvent> addFocusListener(EventListener<FocusEvent> listener) {
    return getFocusMixin().addFocusListener(listener);
  }

  /**
   * {@inheritDoc}
   */
  @Override
  public ListenerRegistration<BlurEvent> addBlurListener(EventListener<BlurEvent> listener) {
    return getFocusMixin().addBlurListener(listener);
  }

  /**
   * Checks if the component has focus.
   *
   * @see HasFocusStatus
   *
   * @return true if the component has focus, false if not.
   */
  protected boolean componentHasFocus() {
    return getFocusMixin().hasFocus();
  }

  /**
   * {@inheritDoc}
   */
  @Override
  protected void attachControlCallbacks() {
    super.attachControlCallbacks();
    if (focusMixin != null) {
      focusMixin.attachControlCallbacks();
    }
  }

  /**
   * {@inheritDoc}
   */
  @Override
  protected void onAttach() {
    super.onAttach();
    if (focusMixin != null) {
      focusMixin.onAttach();
    }
  }

  private DwcFocusableMixin<T> getFocusMixin() {
    if (focusMixin == null) {
      focusMixin = new DwcFocusableMixin<>(this);
    }

    return focusMixin;
  }
}

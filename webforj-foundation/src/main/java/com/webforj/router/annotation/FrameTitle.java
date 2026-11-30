package com.webforj.router.annotation;

import com.webforj.i18n.TranslationResolver;
import java.lang.annotation.Documented;
import java.lang.annotation.ElementType;
import java.lang.annotation.Inherited;
import java.lang.annotation.Retention;
import java.lang.annotation.RetentionPolicy;
import java.lang.annotation.Target;
import java.util.Locale;

/**
 * An annotation to set the frame title of the navigation target.
 *
 * <p>
 * The annotation can be used on the component class level to set the frame title of the navigation
 * target.
 * </p>
 *
 * <p>
 * A value that is a translation key is translated. The router sets the translation of that key for
 * the current locale as the title and sets it again when the locale changes. A value without a
 * translation is the title as written.
 * </p>
 *
 * <p>
 * The translation is looked up with {@link TranslationResolver#find(String, Locale, Object...)}. A
 * custom resolver has to implement that method for its titles to be translated.
 * </p>
 *
 * @author Hyyan Abo Fakher
 * @since 24.12
 */
@Target(ElementType.TYPE)
@Retention(RetentionPolicy.RUNTIME)
@Inherited
@Documented
public @interface FrameTitle {
  /**
   * The title of the frame, or the translation key of the title.
   *
   * @return the title of the frame or its translation key
   */
  String value();
}

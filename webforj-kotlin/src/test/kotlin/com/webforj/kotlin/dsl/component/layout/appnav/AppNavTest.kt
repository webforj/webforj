package com.webforj.kotlin.dsl.component.layout.appnav

import com.webforj.component.html.elements.Div
import com.webforj.component.text.Label
import com.webforj.concern.HasComponents
import com.webforj.kotlin.dsl.component.text.label
import com.webforj.kotlin.extension.prefix
import com.webforj.kotlin.extension.prefixSlot
import com.webforj.kotlin.extension.suffix
import com.webforj.kotlin.extension.suffixSlot
import com.webforj.router.history.ParametersBag
import kotlin.test.assertEquals
import org.junit.jupiter.api.AfterEach
import org.junit.jupiter.api.Assertions.assertTrue
import org.junit.jupiter.api.BeforeEach
import org.junit.jupiter.api.Test

class AppNavTest {
  lateinit var root: HasComponents

  @BeforeEach
  fun setUp() {
    root = Div()
  }

  @AfterEach
  fun tearDown() {
    root.removeAll()
  }

  @Test
  fun shouldCreateEmptyAppNav() {
    val appNav = root.appNav()
    assertTrue(root.hasComponent(appNav))
  }

  @Test
  fun shouldCreateAppNavItemWithTextOnly() {
    val appNav = root.appNav {
      val item = appNavItem("Home")
      assertTrue { hasComponent(item) }
      assertEquals("Home", item.text)
    }

    assertTrue(root.hasComponent(appNav))
  }

  @Test
  fun shouldCreateAppNavItemWithTextAndPath() {
    val appNav = root.appNav {
      val item = appNavItem("Home", "/home")
      assertTrue { hasComponent(item) }
      assertEquals("Home", item.text)
      assertEquals("/home", item.path)
    }

    assertTrue(root.hasComponent(appNav))
  }

  @Test
  fun shouldCreateAppNavItemWithAllParameters() {
    val parameters =
      ParametersBag.of(
        mapOf(
          "id" to "123",
          "action" to "edit",
        ),
      )
    val appNav = root.appNav {
      val item = appNavItem("Edit", "/edit/123", routeParameters = parameters)
      assertEquals("Edit", item.text)
      assertEquals("/edit/123", item.path)
      assertEquals(parameters, item.queryParameters)
    }

    assertTrue(root.hasComponent(appNav))
  }

  @Test
  fun shouldCreateAppNavItemWithPrefix() {
    val appNav = root.appNav {
      val item =
        appNavItem("Settings") {
          prefixSlot {
            label("⚙️")
          }
          val prefixComponent = prefix as Label
          assertEquals("⚙️", prefixComponent.text)
        }
      assertEquals("Settings", item.text)
    }

    assertTrue(root.hasComponent(appNav))
  }

  @Test
  fun shouldCreateAppNavItemWithSuffix() {
    val appNav = root.appNav {
      val item =
        appNavItem("Notifications") {
          suffixSlot {
            label("5")
          }
          val suffixComponent = suffix as Label
          assertEquals("5", suffixComponent.text)
        }
      assertEquals("Notifications", item.text)
    }

    assertTrue(root.hasComponent(appNav))
  }

  @Test
  fun shouldCreateExample() {
    val appNav = root.appNav {
      val homeItem = appNavItem("Home", "/home")
      val profileItem = appNavItem("Profile", "/profile")
      val searchItem = appNavItem("Search")
      val settingsItem =
        appNavItem("Settings", "/settings") {
          prefixSlot {
            label("⚙️")
          }
          val prefixComponent = prefix as Label
          assertEquals("⚙️", prefixComponent.text)
          suffixSlot {
            label("new")
          }
          val suffixComponent = suffix as Label
          assertEquals("new", suffixComponent.text)
        }

      assertEquals("Home", homeItem.text)
      assertEquals("/home", homeItem.path)
      assertEquals("Profile", profileItem.text)
      assertEquals("/profile", profileItem.path)
      assertEquals("Search", searchItem.text)
      assertEquals("Settings", settingsItem.text)
      assertEquals("/settings", settingsItem.path)
    }

    assertTrue(root.hasComponent(appNav))
  }

  @Test
  fun shouldConfigureSearch() {
    val appNav = root.appNav {
      search {
        isFieldVisible = true
        placeholder = "Find"
      }
    }

    assertTrue(appNav.search.isFieldVisible)
    assertEquals("Find", appNav.search.placeholder)
  }

  @Test
  fun shouldConfigurePinning() {
    val appNav = root.appNav {
      pinning {
        isEnabled = true
        title = "Pinned Custom Title"
      }
    }

    assertTrue(appNav.pinning.isEnabled)
    assertEquals("Pinned Custom Title", appNav.pinning.title)
  }

  @Test
  fun shouldCreateAppNavItemWithInitializationBlock() {
    val appNav = root.appNav {
      val item =
        appNavItem("Custom Item") {
          text = "Modified Item"
        }
      assertEquals("Modified Item", item.text)
    }

    assertTrue(root.hasComponent(appNav))
  }

  fun shouldCreateAppNavItemWithNestedAppNavItem() {
    root.appNav {
      appNavItem("Profile") {
        val nested = appNavItem("Profile Settings")
        assertEquals("Profile Settings", nested.text)
      }
    }
  }

  @Test
  fun shouldCreateAppNavLabel() {
    val appNav = root.appNav {
      val label = appNavLabel("Analytics")
      assertTrue { hasComponent(label) }
      assertEquals("Analytics", label.text)
    }

    assertTrue(root.hasComponent(appNav))
  }

  @Test
  fun shouldCreateAppNavLabelWithPrefixAndSuffix() {
    val appNav = root.appNav {
      val navLabel =
        appNavLabel("Analytics") {
          prefixSlot {
            label("pie")
          }
          suffixSlot {
            label("2")
          }
          val prefixComponent = prefix as Label
          val suffixComponent = suffix as Label
          assertEquals("pie", prefixComponent.text)
          assertEquals("2", suffixComponent.text)
        }
      assertEquals("Analytics", navLabel.text)
    }

    assertTrue(root.hasComponent(appNav))
  }
}

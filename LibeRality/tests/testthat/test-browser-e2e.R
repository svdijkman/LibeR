test_that("LibeRality renders its teaching design in a real browser", {
  skip_if_not_installed("shinytest2")
  skip_if(Sys.getenv("LIBER_RUN_BROWSER_TESTS") != "true")
  driver <- shinytest2::AppDriver$new(
    LibeRality::liberality_gui(workspace = tempfile("teaching-"), launch.browser = NULL), name = "liberality-browser",
    width = 1366, height = 768, load_timeout = 120000, seed = 20260723
  )
  on.exit(driver$stop(), add = TRUE)
  driver$wait_for_idle()
  expect_identical(driver$get_js("document.title"), "LibeRality")
  expect_match(driver$get_js("document.body.innerText"), "Design")
  expect_false(driver$get_js(
    "document.documentElement.scrollWidth > document.documentElement.clientWidth + 2"
  ))

  keyboard <- driver$get_chromote_session()$Input
  press <- function(key, code, shift = FALSE) {
    for (type in c("keyDown", "keyUp")) {
      keyboard$dispatchKeyEvent(type = type, key = key, code = key,
                                modifiers = if (shift) 8L else 0L,
                                text = if (type == "keyDown" && key == "Enter") "\r" else "",
                                windowsVirtualKeyCode = code)
    }
  }
  # Exercise the native label association and keyboard activation of help.
  driver$wait_for_js("!!document.querySelector('.ly-criterion-picker select')",
                     timeout = 15000)
  driver$run_js("document.querySelector('.ly-criterion-label label').click()")
  expect_true(driver$get_js(
    "document.activeElement.matches('.ly-criterion-picker select')"
  ))
  press("Tab", 9L, shift = TRUE)
  expect_true(driver$get_js(
    "document.activeElement.matches('.ly-criterion-label button')"
  ))
  press("Enter", 13L)
  driver$wait_for_js("!!document.querySelector('.ly-criterion-modal')", timeout = 10000)
  expect_match(driver$get_js("document.querySelector('.ly-criterion-modal').innerText"),
               "D-optimality")
  press("Escape", 27L)
  expect_true(driver$get_js(
    "document.activeElement.matches('.ly-criterion-label button')"
  ))
  # Objectives presents a second picker. Each label targets its own list.
  driver$run_js(
    "[...document.querySelectorAll('.ly-tabs button')]
       .find(b => b.textContent.includes('Objectives')).click()"
  )
  driver$wait_for_js("!!document.querySelector('.ly-main .ly-criterion-picker')",
                     timeout = 10000)
  driver$run_js("document.querySelector('.ly-main .ly-criterion-label label').click()")
  expect_true(driver$get_js("document.activeElement.matches('.ly-main .ly-criterion-picker select')"))

  driver$set_window_size(width = 390, height = 844)
  driver$wait_for_js("window.innerWidth === 390", timeout = 10000)
  expect_true(driver$get_js(
    "document.documentElement.scrollWidth <= document.documentElement.clientWidth + 2"
  ))
  # The switch has a custom appearance but must remain in the tab order.
  driver$run_js("document.querySelector('.ly-project-actions button').focus()")
  press("Tab", 9L, shift = TRUE)
  expect_true(driver$get_js(
    "document.activeElement.matches('.ly-switch input') &&
     getComputedStyle(document.querySelector('.ly-switch i')).outlineStyle !== 'none'"
  ))
  press("Tab", 9L)
  press("Enter", 13L)
  driver$wait_for_js("!!document.querySelector('.ly-modal input')", timeout = 10000)
  expect_identical(driver$get_js("document.querySelector('.ly-modal').ariaLabel"),
                   "Design details")
  expect_true(driver$get_js(
    "(() => { const panel = document.querySelector('.ly-modal');
       const rect = panel.getBoundingClientRect();
       return rect.left >= 0 && rect.right <= innerWidth &&
         panel.scrollWidth <= panel.clientWidth + 2; })()"
  ))
  # Shift-Tab from Close wraps to Save. Tab returns to Close.
  press("Tab", 9L, shift = TRUE)
  expect_identical(driver$get_js("document.activeElement.innerText"), "Save details")
  press("Tab", 9L)
  expect_true(driver$get_js("document.activeElement.matches('.ly-modal header button')"))
  driver$run_js("document.querySelector('.ly-modal .ly-field span').click()")
  expect_true(driver$get_js("document.activeElement.matches('.ly-modal input')"))
  press("Escape", 27L)
  expect_false(driver$get_js("!!document.querySelector('.ly-modal')"))
  expect_identical(driver$get_js("document.activeElement.innerText"), "Edit details")
})

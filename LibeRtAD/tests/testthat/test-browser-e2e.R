test_that("LibeRtAD renders in a real browser", {
  skip_if_not_installed("shinytest2")
  skip_if(Sys.getenv("LIBER_RUN_BROWSER_TESTS") != "true")
  driver <- shinytest2::AppDriver$new(
    LibeRtAD::libertad_gui(launch.browser = NULL), name = "libertad-browser",
    width = 1366, height = 768, load_timeout = 120000, seed = 20260723
  )
  on.exit(driver$stop(), add = TRUE)
  driver$wait_for_idle()
  expect_identical(driver$get_js("document.title"), "LibeRtAD")
  expect_match(driver$get_js("document.body.innerText"), "Benchmark")
  expect_false(driver$get_js(
    "document.documentElement.scrollWidth > document.documentElement.clientWidth + 2"
  ))

  keyboard <- driver$get_chromote_session()$Input
  press <- function(key, code) {
    for (type in c("keyDown", "keyUp")) {
      keyboard$dispatchKeyEvent(type = type, key = key, code = key,
                                text = if (type == "keyDown" && key == "Enter") "\r" else "",
                                windowsVirtualKeyCode = code)
    }
  }
  driver$wait_for_js("!!document.querySelector('.ad-config select')", timeout = 15000)
  driver$run_js("document.querySelector('.ad-form-pair label span').click()")
  expect_true(driver$get_js(
    "document.activeElement.matches('.ad-form-pair input') &&
     document.activeElement.labels[0].innerText.includes('Requested calls')"
  ))
  keyboard$insertText(text = "2")
  calls <- driver$get_js("document.activeElement.value")
  expect_match(calls, "2")

  driver$set_window_size(width = 390, height = 844)
  driver$wait_for_js("window.innerWidth === 390", timeout = 10000)
  expect_true(driver$get_js(
    "document.documentElement.scrollWidth <= document.documentElement.clientWidth + 2"
  ))
  # Tab skips both translated panels while they are closed.
  driver$run_js("document.querySelector('.ad-theme-switch input').focus()")
  press("Tab", 9L)
  expect_true(driver$get_js("document.activeElement.matches('.ad-tabs button')"))
  driver$run_js("document.querySelector('.ad-config-toggle').focus()")
  press("Enter", 13L)
  driver$wait_for_js(
    "document.querySelector('.ad-config.open')?.getBoundingClientRect().right <= innerWidth",
    timeout = 10000
  )
  expect_true(driver$get_js(
    "document.activeElement.matches('.ad-config select') &&
     document.querySelector('.ad-main').inert &&
     document.querySelector('.ad-config-toggle').ariaExpanded === 'true'"
  ))
  press("Tab", 9L)
  expect_identical(driver$get_js("document.activeElement.value"), calls)
  press("Tab", 9L)
  press("Tab", 9L)
  expect_true(driver$get_js(
    "document.activeElement.matches('.ad-check input') &&
     getComputedStyle(document.activeElement.nextElementSibling).outlineStyle !== 'none'"
  ))
  driver$run_js("document.querySelector('.ad-check span').click()")
  expect_false(driver$get_js("document.querySelector('.ad-check input').checked"))
  press("Escape", 27L)
  expect_true(driver$get_js(
    "document.activeElement.matches('.ad-config-toggle') &&
     document.activeElement.ariaExpanded === 'false' &&
     !document.querySelector('.ad-main').inert"
  ))

  # Returning to desktop while navigation is open cannot leave settings inert.
  driver$run_js("document.querySelector('.ad-nav-toggle').focus()")
  press("Enter", 13L)
  driver$wait_for_js("document.activeElement.matches('.ad-sidebar.open button')",
                     timeout = 10000)
  driver$set_window_size(width = 1366, height = 768)
  driver$wait_for_js("!document.querySelector('.ad-drawer-backdrop')", timeout = 10000)
  driver$run_js("document.querySelector('.ad-config select').focus()")
  expect_true(driver$get_js("document.activeElement.matches('.ad-config select')"))
  expect_false(driver$get_js("document.querySelector('.ad-check input').checked"))
})

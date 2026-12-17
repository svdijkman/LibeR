test_that("LibeRator renders an isolated teaching session in a real browser", {
  skip_if_not_installed("shinytest2")
  skip_if(Sys.getenv("LIBER_RUN_BROWSER_TESTS") != "true")
  app <- LibeRator::lator_gui(
    session_workspace = TRUE, auto_unlock_session = TRUE,
    teaching_example = TRUE, launch.browser = NULL
  )
  driver <- shinytest2::AppDriver$new(
    app, name = "liberator-browser", width = 1366, height = 768,
    load_timeout = 120000, seed = 20260723
  )
  on.exit(driver$stop(), add = TRUE)
  driver$wait_for_idle()
  # Initial Shiny idle can precede rendering the teaching session.
  driver$wait_for_js("document.body.innerText.includes('Teaching patient')",
                     timeout = 15000)
  expect_identical(driver$get_js("document.title"), "LibeRator")
  expect_match(driver$get_js("document.body.innerText"), "Teaching patient")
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
  # The add/info actions beside the labels must not take their clicks.
  for (label in c("Medication", "Population model")) {
    driver$run_js(sprintf(
      "[...document.querySelectorAll('.lr-label-action label')]
         .find(l => l.textContent === '%s').click()", label
    ))
    expect_identical(driver$get_js("document.activeElement.labels[0].textContent"), label)
    expect_true(driver$get_js("document.activeElement.matches('.lr-model-select select')"))
  }

  driver$set_window_size(width = 390, height = 844)
  driver$wait_for_js("window.innerWidth === 390", timeout = 10000)
  expect_true(driver$get_js(
    "document.documentElement.scrollWidth <= document.documentElement.clientWidth + 2"
  ))
  driver$run_js("document.querySelector('.lr-theme-switch input').focus()")
  press("Tab", 9L)
  expect_true(driver$get_js("document.activeElement.matches('.lr-tabs button')"))
  driver$run_js("document.querySelector('.lr-sidebar-toggle').focus()")
  press("Enter", 13L)
  driver$wait_for_js(
    "document.querySelector('.lr-sidebar.open')?.getBoundingClientRect().left >= 0",
    timeout = 10000
  )
  expect_true(driver$get_js(
    "document.activeElement.matches('.lr-sidebar button') &&
     document.querySelector('.lr-main').inert"
  ))
  # Dismiss only the nested medication dialog, preserving the dose draft.
  driver$run_js(
    "[...document.querySelectorAll('.lr-sidebar button')]
       .find(b => b.textContent.includes('Dose')).focus()"
  )
  press("Enter", 13L)
  driver$wait_for_js("!!document.querySelector('.lr-modal input')", timeout = 10000)
  expect_true(driver$get_js(
    "document.activeElement.matches('.lr-modal input') &&
     document.activeElement.labels[0].textContent.includes('Timeline time')"
  ))
  keyboard$insertText(text = "12")
  press("Tab", 9L)
  press("Tab", 9L)
  expect_true(driver$get_js("document.activeElement.matches('.lr-modal .lr-add-medication')"))
  press("Enter", 13L)
  driver$wait_for_js("document.querySelectorAll('.lr-modal').length === 2",
                     timeout = 10000)
  expect_identical(driver$get_js("document.activeElement.closest('.lr-modal').ariaLabel"),
                   "Add medication")
  expect_true(driver$get_js(
    "[...document.querySelectorAll('.lr-modal')].every(panel => {
       const rect = panel.getBoundingClientRect();
       return rect.left >= 0 && rect.right <= innerWidth &&
         panel.scrollWidth <= panel.clientWidth + 2; })"
  ))
  press("Escape", 27L)
  expect_true(driver$get_js(
    "document.querySelectorAll('.lr-modal').length === 1 &&
     document.activeElement.matches('.lr-modal .lr-add-medication') &&
     document.querySelector('.lr-modal input').value === '12'"
  ))
  press("Escape", 27L)
  expect_true(driver$get_js(
    "document.activeElement.matches('.lr-sidebar.open button') &&
     document.activeElement.textContent.includes('Dose')"
  ))
  press("Escape", 27L)
  expect_true(driver$get_js(
    "document.activeElement.matches('.lr-sidebar-toggle') &&
     document.activeElement.ariaExpanded === 'false' &&
     !document.querySelector('.lr-main').inert"
  ))
  press("Tab", 9L)
  press("Enter", 13L)
  driver$wait_for_js("document.activeElement.matches('.lr-right.open')", timeout = 10000)
  press("Escape", 27L)
  expect_true(driver$get_js("document.activeElement.matches('.lr-rail-toggle')"))
})

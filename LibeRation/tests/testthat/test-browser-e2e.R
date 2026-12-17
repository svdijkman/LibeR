test_that("real browser preserves full-page layout and modal reachability", {
  skip_if_not_installed("shinytest2")
  skip_if(Sys.getenv("LIBER_RUN_BROWSER_TESTS") != "true")
  root <- tempfile("liber-browser-")
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  # Launch the installed app in the child so the driver need not reconstruct
  # the server's mutually dependent session-local closures from globals.
  dir.create(root)
  writeLines(
    'LibeRation::liber_gui(workspace = "workspace", queue = FALSE, launch.browser = NULL)',
    file.path(root, "app.R")
  )
  driver <- shinytest2::AppDriver$new(
    root, name = "liberation-layout", width = 1366, height = 768,
    load_timeout = 120000, seed = 20260722
  )
  on.exit(driver$stop(), add = TRUE)
  # Periodic server work can keep Shiny busy while the page is interactive.
  driver$wait_for_js(
    "!!document.querySelector(\"button[title='Create a new project']\")",
    timeout = 15000
  )
  expect_identical(driver$get_js("document.title"), "LibeRation")
  expect_true(driver$get_js("!!document.querySelector('.liberation-app-root')"))
  expect_false(driver$get_js(
    "document.documentElement.scrollWidth > document.documentElement.clientWidth + 2"
  ))

  driver$run_js(paste(
    "Array.from(document.querySelectorAll('button'))",
    ".find(x => x.title === 'Create a new project').click()"
  ))
  opened <- paste0(
    "Array.from(document.querySelectorAll('.lw-modal-header strong'))",
    ".some(x => x.textContent === 'New project')"
  )
  driver$wait_for_js(opened, timeout = 15000)
  expect_true(driver$get_js(opened))
  expect_true(driver$get_js(paste(
    "(() => { const modal=document.querySelector('.lw-modal');",
    "if(!modal) return false; const r=modal.getBoundingClientRect();",
    "return r.top >= 0 && r.bottom <= window.innerHeight + 1; })()"
  )))
  driver$run_js("document.querySelector('.lw-modal-close').click()")
  driver$wait_for_js("!document.querySelector('.lw-modal')", timeout = 15000)

  expect_true(driver$get_js(paste(
    "(() => { const panel=document.querySelector('.lw-page-host');",
    "if(!panel) return false; panel.scrollTop=panel.scrollHeight;",
    "return panel.scrollTop + panel.clientHeight >= panel.scrollHeight - 2; })()"
  )))

  # Clipping document overflow alone could hide the theme and support
  # controls. Hit-test their centres and verify the header contains them.
  for (width in c(320L, 390L)) {
    driver$set_window_size(width, 844L)
    driver$wait_for_js(sprintf("window.innerWidth === %d", width))
    expect_true(driver$get_js(paste(
      "(() => { const h=document.querySelector('.lw-app-header').getBoundingClientRect();",
      "const controls=[...document.querySelectorAll('.lw-app-header button, .lw-app-header label')];",
      "return document.documentElement.scrollWidth <= innerWidth + 1 && controls.length >= 3 &&",
      "controls.every(x => { const r=x.getBoundingClientRect();",
      "return r.left>=0 && r.right<=innerWidth+1 && r.top>=h.top && r.bottom<=h.bottom+1 &&",
      "x.contains(document.elementFromPoint(r.x+r.width/2, r.y+r.height/2)); }); })()"
    )), info = paste("header at", width))
  }
  theme <- "document.querySelector('.lw-theme-toggle input[aria-label=\"Dark mode\"]')"
  original <- driver$get_js(paste0(theme, ".checked"))
  driver$run_js("document.querySelector('.lw-theme-toggle').click()")
  driver$wait_for_js(paste0(theme, ".checked !== ", tolower(as.character(original))))
  expect_identical(driver$get_js("!!document.querySelector('.lw-legacy-shell.theme-dark')"),
                   !original)
  driver$run_js("document.querySelector('.lw-theme-toggle').click()")
  driver$wait_for_js(paste0(theme, ".checked === ", tolower(as.character(original))))

  opener <- "document.querySelector(\"button[title='Create a new project']\")"
  driver$run_js(paste0(opener, ".scrollIntoView({block:'center'});", opener, ".focus();", opener, ".click()"))
  driver$wait_for_js(opened, timeout = 15000)
  driver$wait_for_js("document.activeElement.matches('.lw-modal input[data-initial-focus]')")
  expect_true(driver$get_js(paste(
    "(() => {const m = document.querySelector('[role=dialog][aria-modal=true][aria-label=\"New project\"]');",
    "if (!m || !document.activeElement.labels.length) return false;",
    "const r=m.getBoundingClientRect(); return r.left>=0 && r.right<=innerWidth+1 &&",
    "r.top>=0 && r.bottom<=innerHeight+1 && m.scrollWidth<=m.clientWidth+1;})()"
  )))
  keyboard <- driver$get_chromote_session()$Input
  press <- function(key, code, shift = FALSE) {
    for (type in c("keyDown", "keyUp")) {
      keyboard$dispatchKeyEvent(type = type, key = key, code = key,
                                windowsVirtualKeyCode = code, modifiers = if (shift) 8L else 0L)
    }
  }
  press("Tab", 9L, TRUE)
  driver$wait_for_js("document.activeElement.matches('.lw-modal-close')")
  press("Tab", 9L, TRUE)
  driver$wait_for_js("document.activeElement.matches('.lw-modal-footer button:enabled')")
  press("Tab", 9L)
  driver$wait_for_js("document.activeElement.matches('.lw-modal-close')")
  press("Escape", 27L)
  driver$wait_for_js("!document.querySelector('.lw-modal')")
  # React runs the focus-restoring effect cleanup after removing the dialog.
  driver$wait_for_js(paste0("document.activeElement === ", opener), timeout = 5000)
  expect_true(driver$get_js(paste0("document.activeElement === ", opener)))
})

test_that("large dataset remains metadata-only until explicitly requested", {
  model <- LibeRation::nm_model(
    INPUT = c("ID", "TIME", "EVID", "AMT"), ADVAN = 1,
    PRED = "CL=THETA(1);V=THETA(2);S1=V",
    THETAS = data.frame(THETA = 1:2, Value = c(2, 20))
  )
  data <- data.frame(
    ID = rep(seq_len(1000), each = 100), TIME = rep(seq(0, 24, length.out = 100), 1000),
    EVID = 0L, AMT = 0
  )
  payload <- LibeRation::liber_workbench(model, data, data_payload = FALSE)$x$tag$attribs
  expect_false(payload$dataset$payload_loaded)
  expect_length(payload$dataset$preview, 0L)
  expect_length(payload$dataset$plot_rows, 0L)
  expect_lt(as.numeric(object.size(payload)), 2e6)
})

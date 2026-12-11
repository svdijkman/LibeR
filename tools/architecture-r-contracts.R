# Shared parsed-R dependency helpers for architecture gates.
# Source into a scope containing `root`, the normalized ecosystem root path.
# Comments and string literals are not dependencies; this is intentionally a
# direct-syntax gate, not a transitive or dynamic call-graph proof.
calls_in <- function(expression) {
  result <- character()
  walk <- function(node) {
    if (!is.call(node) && !is.expression(node) && !is.pairlist(node)) return(invisible(NULL))
    if (is.call(node)) {
      head <- node[[1L]]
      if (is.symbol(head) && as.character(head) %in% c("::", ":::")) {
        result <<- c(result, paste0(as.character(node[[2L]]), "::", as.character(node[[3L]])))
      } else if (is.symbol(head)) result <<- c(result, as.character(head))
      else if (is.call(head) && is.symbol(head[[1L]]) &&
               as.character(head[[1L]]) %in% c("::", ":::")) {
        result <<- c(result, paste0(as.character(head[[2L]]), "::", as.character(head[[3L]])))
      }
    }
    for (i in seq_along(node)) {
      if (identical(node[[i]], quote(expr = ))) next
      walk(node[[i]])
    }
  }
  walk(expression)
  unique(result)
}
# Guard the guard: strings/comments must not create dependencies; qualified and
# nested calls must still be detected.
stopifnot(
  all(c("shiny::reactive", "readRDS") %in% calls_in(parse(text = "f <- function() shiny::reactive(readRDS('x'))"))),
  "shiny::reactive" %in% calls_in(parse(text = "factory <- shiny::reactive; factory(1)")),
  !"shiny::reactive" %in% calls_in(parse(text = "x <- 'shiny::reactive()' # shiny::reactive()"))
)
check_r <- function(path, forbidden_namespaces, forbidden_calls) {
  full <- file.path(root, path)
  if (!file.exists(full)) stop("Missing architectural boundary: ", path, call. = FALSE)
  calls <- calls_in(parse(full))
  bare <- sub("^.*::", "", calls)
  namespaces <- sub("::.*$", "", calls[grepl("::", calls, fixed = TRUE)])
  bad <- unique(c(intersect(namespaces, forbidden_namespaces), intersect(bare, forbidden_calls)))
  if (length(bad)) stop("Forbidden dependency in ", path, ": ", paste(bad, collapse = ", "), call. = FALSE)
}

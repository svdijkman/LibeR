# Encrypted immutable endpoint registry; public API and storage schema preserved.
#' List built-in templates and registered endpoint definitions
#' @param workspace Optional unlocked workspace.
#' @export
lator_endpoint_library <- function(workspace = NULL) {
  builtins <- do.call(rbind, lapply(.lator_builtin_endpoints(), as.data.frame, stringsAsFactors = FALSE))
  if (is.null(workspace)) return(builtins)
  workspace <- .lator_require_workspace(workspace)
  catalog <- .lator_encrypt_read(file.path(workspace$paths$endpoints, "catalog.enc"), workspace$key, list(items = list()))
  if (!length(catalog$items)) return(builtins)
  registered <- do.call(rbind, lapply(catalog$items, function(item) data.frame(
    id = item$id, name = item$name, kind = item$kind,
    constructor = "",
    description = paste(item$drug, item$status, paste0("v", item$version)), stringsAsFactors = FALSE
  )))
  rbind(builtins, registered)
}

#' Register an encrypted endpoint definition
#'
#' Registered endpoint versions are immutable. Re-registering the same
#' `id@version` is rejected; modifications must use a new version.
#' @param workspace Unlocked workspace.
#' @param endpoint Endpoint to register.
#' @param actor Audit actor.
#' @export
lator_endpoint_register <- function(workspace, endpoint, actor = "local-session") {
  workspace <- .lator_require_workspace(workspace)
  endpoint <- lator_endpoint_validate(endpoint)
  .lator_with_lock(workspace, "workspace-write", function() {
    catalog_path <- file.path(workspace$paths$endpoints, "catalog.enc")
    catalog <- .lator_encrypt_read(catalog_path, workspace$key, list(items = list()))
    key <- paste(endpoint$id, endpoint$version, sep = "@")
    if (key %in% names(catalog$items)) {
      .lator_stop(
        "Endpoint ", key,
        " is already registered; create a new endpoint version instead."
      )
    }
    token <- .lator_record_token(key, workspace$key)
    path <- file.path(workspace$paths$endpoints, paste0(token, ".enc"))
    .lator_atomic_encrypt_save(endpoint, path, workspace$key)
    catalog$items[[key]] <- endpoint[c("id", "name", "drug", "kind", "status", "version", "source")]
    .lator_atomic_encrypt_save(catalog, catalog_path, workspace$key)
    .lator_audit_append(workspace, "endpoint_registered", "endpoint", key,
                        list(status = endpoint$status, hash = .lator_hash(endpoint)), actor)
    invisible(endpoint)
  })
}

.lator_endpoint_get <- function(workspace, id, version = NULL) {
  workspace <- .lator_require_workspace(workspace)
  catalog_path <- file.path(workspace$paths$endpoints, "catalog.enc")
  catalog <- .lator_encrypt_read(catalog_path, workspace$key, list(items = list()))
  keys <- names(catalog$items)
  matched <- keys[vapply(catalog$items, function(item) {
    identical(item$id, id) && (is.null(version) || identical(item$version, version))
  }, logical(1))]
  if (!length(matched)) .lator_stop("Unknown registered endpoint: ", id)
  key <- utils::tail(sort(matched), 1L)
  token <- .lator_record_token(key, workspace$key)
  lator_endpoint_validate(.lator_encrypt_read(
    file.path(workspace$paths$endpoints, paste0(token, ".enc")), workspace$key, NULL
  ))
}

.lator_registered_endpoints <- function(workspace) {
  catalog <- .lator_encrypt_read(file.path(workspace$paths$endpoints, "catalog.enc"),
                                 workspace$key, list(items = list()))
  if (!length(catalog$items)) return(list())
  result <- lapply(catalog$items, function(item) .lator_endpoint_get(workspace, item$id, item$version))
  names(result) <- names(catalog$items)
  result
}

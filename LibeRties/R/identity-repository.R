.ls_registry_path <- function(root) {
  file.path(.ls_ensure_dir(file.path(root, "server")), "users.rds")
}

.ls_registry_load <- function(root) {
  path <- .ls_registry_path(root)
  if (!file.exists(path)) return(list())
  users <- .ls_read_rds(path)
  if (!is.list(users) || (length(users) && is.null(names(users)))) {
    .ls_stop("The LibeRties user registry is invalid.")
  }
  users
}

.ls_registry_save <- function(root, users) {
  .ls_atomic_save_rds(users, .ls_registry_path(root))
}

.ls_with_registry_lock <- function(root, operation, timeout = 5) {
  lock <- paste0(.ls_registry_path(root), ".lock")
  .liber_shared_with_lock(
    lock, operation, timeout = timeout,
    error = function(message) .ls_stop(message)
  )
}


# Root-bound registry port. Construction does not touch disk; the transaction
# holds the established registry lock across all reads, writes and dependent
# account-storage operations. No credentials are copied into presentation state.
.ls_identity_repository <- function(root) {
  read <- function() .ls_registry_load(root)
  write <- function(users) .ls_registry_save(root, users)
  transaction <- function(operation) {
    .ls_with_registry_lock(root, function() operation(read, write))
  }
  list(read = read, transaction = transaction)
}
.ls_storage_bytes <- function(root, username) {
  path <- file.path(root, "users", username)
  if (!dir.exists(path)) return(0)
  files <- list.files(path, recursive = TRUE, full.names = TRUE, all.files = TRUE,
                      include.dirs = FALSE, no.. = TRUE)
  if (!length(files)) return(0)
  sum(file.info(files)$size, na.rm = TRUE)
}

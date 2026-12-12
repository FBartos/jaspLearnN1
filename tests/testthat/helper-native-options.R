# Keep component keys as arrays and distinguish doubles from integers, like
# the native form. A shape or type change invalidates unrelated result caches.
nativeOptionsJson <- function(options) {
  preserveKeys <- function(x) {
    if (!is.list(x)) return(x)
    for (key in c("value", "name"))
      if (is.character(x[[key]])) x[[key]] <- as.list(x[[key]])
    lapply(x, preserveKeys)
  }
  jsonlite::toJSON(preserveKeys(options), auto_unbox = TRUE, digits = NA, null = "null",
                   always_decimal = TRUE)
}

# The form initializes a session and fills in missing connection controls.
# To test an older or incomplete request, restore only the omitted field
# after form binding, before the real analysis and export handlers run.
withNetworkInput <- function(code, edit) {
  run <- getFromNamespace("Network", "jaspLearnN1")
  testthat::with_mocked_bindings(code, Network = function(jaspResults, dataset, options) {
    run(jaspResults, dataset, edit(options))
  }, .package = "jaspLearnN1")
}

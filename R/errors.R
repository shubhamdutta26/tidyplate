# Raise a package-specific error with a common parent class.
abort_tidyplate <- function(message, class) {
  rlang::abort(
    message = message,
    class = c(class, "tidyplate_error"),
    call = NULL
  )
}

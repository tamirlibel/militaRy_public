# Default locations.
#
# Defaults never use the working directory or platform-specific variables.
# Metadata caches go under the user cache directory; downloaded files, exports
# and run outputs go under the user data directory. Each default can still be
# overridden by the relevant argument or environment variable.

.mp_user_path <- function(which = c("cache", "data"), ...) {
  which <- match.arg(which)
  file.path(tools::R_user_dir("militaRy", which = which), ...)
}

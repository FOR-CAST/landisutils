## A path as the package writes it: forward slashes and no doubled separators. Tests compare
## paths through it because a temporary directory can end in a separator (macOS) or use
## backslashes (Windows), and file.path() keeps both.
tidy_path <- function(p) as.character(fs::path_tidy(p))

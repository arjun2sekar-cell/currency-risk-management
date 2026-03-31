get_project_root <- function() {
  candidates <- unique(c(
    normalizePath(getwd(), mustWork = FALSE),
    normalizePath(file.path(getwd(), ".."), mustWork = FALSE)
  ))

  for (path in candidates) {
    if (dir.exists(file.path(path, "data", "raw")) &&
        dir.exists(file.path(path, "scripts"))) {
      return(path)
    }
  }

  stop("Could not locate the project root. Run the script from the repo root or the scripts directory.")
}

data_path <- function(filename = "") {
  file.path(get_project_root(), "data", "raw", filename)
}

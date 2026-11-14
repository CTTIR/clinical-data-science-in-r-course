# Inspect syntax without executing lessons or relying on locally installed extras.
collect_packages <- function(expr) {
  found <- character()
  walk <- function(node) {
    if (is.call(node)) {
      head <- node[[1L]]
      if (is.symbol(head)) {
        name <- as.character(head)
        if (name %in% c("::", ":::", "library", "require", "requireNamespace") &&
            length(node) >= 2L && (is.symbol(node[[2L]]) || is.character(node[[2L]]))) {
          found <<- c(found, as.character(node[[2L]]))
        }
      }
      for (part in as.list(node)) if (!missing(part)) walk(part)
    } else if (is.expression(node) || is.pairlist(node)) {
      for (part in as.list(node)) if (!missing(part)) walk(part)
    }
  }
  walk(expr)
  unique(found)
}
# Both attached and namespace-only calls count; strings/comments do not.
stopifnot(setequal(collect_packages(parse(text =
  'library(ggplot2); require("dagitty"); mclust::adjustedRandIndex(x,y); requireNamespace("scales"); "fake::call"')),
  c("ggplot2", "dagitty", "mclust", "scales")))
files <- c(list.files("r", pattern = "\\.R$", full.names = TRUE), "tests/course-helpers.R")
stopifnot(length(files) > 1L)
required <- unique(unlist(lapply(files, function(path) collect_packages(parse(path)))))
workflow <- readLines(".github/workflows/labs.yaml", warn = FALSE)
lines <- grep("^[[:space:]]+any::[[:alnum:].]+[[:space:]]*$", workflow, value = TRUE)
declared <- sub("^[[:space:]]+any::([[:alnum:].]+)[[:space:]]*$", "\\1", lines)
standard <- rownames(installed.packages(priority = c("base", "recommended")))
missing <- setdiff(required, c(declared, standard))
if (length(missing)) stop("Undeclared direct lab dependencies: ", paste(sort(missing), collapse = ", "))
cat("All direct lab dependencies are declared or supplied with R:\n", paste(sort(required), collapse = ", "), "\n")

#' Print the sessionInfo in a way that is usable in knitr/rmarkdown reports
#'
#' Each package is shown with its version and, when it was installed from a
#' git repository, the commit it was installed from: its \code{GithubSHA1}
#' (as remotes writes for a GitHub install), or else its \code{RemoteSha} when
#' that is a 40-character commit hash (as \code{remotes::install_git()} and pak
#' write).  A \code{RemoteSha} that is not a commit hash, such as the version
#' pak writes there for a CRAN package, is not shown.
#'
#' @param x The output of sessionInfo() (if missing, it is generated)
#' @param ... Ignored
#' @return A knitr \code{asis_output()} version of the session info.
#' @importFrom utils sessionInfo
#' @export
knit_print.sessionInfo <- function(x, ...) {
  if (missing(x))
    x <- utils::sessionInfo()
  otherpkg <- sapply(x$otherPkgs, FUN=session_package_name)
  namespacepkg <- sapply(x$loadedOnly, FUN=session_package_name)
  ret <-
    c(paste("*", c(x$R.version$version.string,
                   paste("Platform:", x$platform))),
      paste("* Locale:", paste(strsplit(x$locale, ";")[[1]], collapse=", ")),
      "* Packages",
      paste("    * Base:", paste(x$basePkgs, collapse=", ")),
      paste("    * Attached:", paste(otherpkg, collapse="; ")),
      paste("    * Namespaces (not attached):", paste(namespacepkg, collapse="; ")))
  knitr::asis_output(paste(ret, collapse="\n"))
}

# A package of a sessionInfo() as "Package(Version)", with the commit it was
# installed from after the version when knit_print.sessionInfo() shows one.
session_package_name <- function(x) {
  sprintf("%s(%s%s)", x$Package, x$Version, session_package_commit(x))
}

# The commit package description `x` was installed from, as text to follow its
# version: ", GithubSHA1: <sha>", else ", RemoteSha: <sha>" when RemoteSha is a
# 40-character commit hash, else "".
session_package_commit <- function(x) {
  if ("GithubSHA1" %in% names(x)) {
    return(paste(", GithubSHA1:", soft_hyphenate(x$GithubSHA1)))
  }
  sha <- x$RemoteSha
  if (is.character(sha) && length(sha) == 1 && !is.na(sha) && grepl("^[0-9a-f]{40}$", sha)) {
    return(paste(", RemoteSha:", soft_hyphenate(sha)))
  }
  ""
}

soft_hyphenate <- function(x, character_width = 8) {
  pattern <- sprintf("(.{%d})", character_width)
  ret <- gsub(x = x, pattern = pattern, replacement = "\\1\u00ad")
  # Drop hyphenation at the end in case there are exactly 8 characters
  gsub(x = ret, pattern = "\u00ad$", replacement = "")
}

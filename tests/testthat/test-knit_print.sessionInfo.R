test_that("soft_hyphenate inserts soft hyphens", {
  # 8-char string: no trailing hyphen
  expect_equal(soft_hyphenate("12345678"), "12345678")
  # 9-char string: hyphen after position 8
  expect_equal(soft_hyphenate("123456789"), paste0("12345678", "­", "9"))
  # 16-char string with width=8: hyphen at 8
  result <- soft_hyphenate("1234567890123456", character_width = 8)
  expect_equal(result, paste0("12345678", "­", "90123456"))
})

test_that("knit_print.sessionInfo generates session info output", {
  result <- knit_print.sessionInfo()
  expect_true(inherits(result, "knit_asis"))
  expect_true(grepl(R.version$version.string, as.character(result), fixed = TRUE))
})

test_that("knit_print.sessionInfo accepts explicit sessionInfo argument", {
  si <- utils::sessionInfo()
  result <- knit_print.sessionInfo(si)
  expect_true(inherits(result, "knit_asis"))
})

test_that("knit_print.sessionInfo handles GithubSHA1 in package entry", {
  # Construct a minimal mock sessionInfo-like object that has a GithubSHA1 entry
  mock_pkg <- list(Package = "mypkg", Version = "1.0", GithubSHA1 = "abc123def456")
  si <- utils::sessionInfo()
  si$otherPkgs <- list(mypkg = mock_pkg)
  result <- knit_print.sessionInfo(si)
  expect_true(grepl("GithubSHA1", as.character(result), fixed = TRUE))
  # soft_hyphenate inserts a soft hyphen after 8 chars, so search for the first 8
  expect_true(grepl("abc123de", as.character(result), fixed = TRUE))
})

test_that("a package installed from a git commit shows its RemoteSha", {
  sha <- "0123456789abcdef0123456789abcdef01234567"
  hyphenated <- paste(substring(sha, seq(1, 33, by = 8), seq(8, 40, by = 8)), collapse = "\u00ad")
  git_pkg <- list(Package = "gitpkg", Version = "0.1.0", RemoteType = "xgit", RemoteSha = sha)
  expect_equal(session_package_name(git_pkg), paste0("gitpkg(0.1.0, RemoteSha: ", hyphenated, ")"))
  si <- utils::sessionInfo()
  si$otherPkgs <- list(gitpkg = git_pkg)
  expect_true(grepl(
    paste0("* Attached: gitpkg(0.1.0, RemoteSha: ", hyphenated, ")"), as.character(knit_print.sessionInfo(si)),
    fixed = TRUE
  ))
})

test_that("a RemoteSha that is not a 40-character commit hash is not shown", {
  # pak writes the version as the RemoteSha of a CRAN package.
  expect_equal(session_package_name(list(Package = "abind", Version = "1.4-8", RemoteSha = "1.4-8")), "abind(1.4-8)")
  expect_equal(session_package_name(list(Package = "short", Version = "1.0", RemoteSha = "abc123")), "short(1.0)")
  upper <- toupper("0123456789abcdef0123456789abcdef01234567")
  expect_equal(session_package_name(list(Package = "upper", Version = "1.0", RemoteSha = upper)), "upper(1.0)")
  expect_equal(session_package_name(list(Package = "none", Version = "1.0")), "none(1.0)")
})

test_that("GithubSHA1 is shown in preference to RemoteSha", {
  sha <- "0123456789abcdef0123456789abcdef01234567"
  pkg <- list(Package = "ghpkg", Version = "1.0", RemoteSha = sha, GithubSHA1 = sha)
  expect_equal(session_package_name(pkg), paste0("ghpkg(1.0, GithubSHA1: ", soft_hyphenate(sha), ")"))
})

context("Helpers")

test_that("`getUrlBase`", {
  PRODUCTION <- "https://dataspace.cavd.org"
  STAGING <- "https://dataspace-staging.cavd.org"

  expect_equal(DataSpaceR:::getUrlBase(FALSE), PRODUCTION)
  expect_equal(DataSpaceR:::getUrlBase(TRUE), STAGING)

  assign("labkey.url.base", PRODUCTION, envir = .GlobalEnv)
  expect_equal(DataSpaceR:::getUrlBase(FALSE), PRODUCTION)
  expect_equal(DataSpaceR:::getUrlBase(TRUE), PRODUCTION)
  suppressWarnings(rm("labkey.url.base", envir = .GlobalEnv))
})

test_that("`getUserEmail`", {
  url <- "https://dataspace.cavd.org"
  email <- "jkim2345@scharp.org"

  expect_equal(DataSpaceR:::getUserEmail(url, email), email)
  expect_match(DataSpaceR:::getUserEmail(url, NULL), "\\w+@\\w+")

  assign("labkey.user.email", email, envir = .GlobalEnv)
  expect_equal(DataSpaceR:::getUserEmail(url, email), email)
  suppressWarnings(rm("labkey.user.email", envir = .GlobalEnv))
})

test_that("`getUserEmail` parses username when netrc contains comments", {
  url <- "https://dataspace.cavd.org"
  old_home <- Sys.getenv("HOME", unset = NA)
  had_user_email <- exists("labkey.user.email", envir = .GlobalEnv, inherits = FALSE)
  if (had_user_email) {
    old_user_email <- get("labkey.user.email", envir = .GlobalEnv, inherits = FALSE)
    rm("labkey.user.email", envir = .GlobalEnv)
  }
  tmp_home <- tempfile("home_")
  dir.create(tmp_home)
  on.exit({
    if (had_user_email) {
      assign("labkey.user.email", old_user_email, envir = .GlobalEnv)
    } else if (exists("labkey.user.email", envir = .GlobalEnv, inherits = FALSE)) {
      rm("labkey.user.email", envir = .GlobalEnv)
    }
    if (is.na(old_home)) {
      Sys.unsetenv("HOME")
    } else {
      Sys.setenv(HOME = old_home)
    }
    unlink(tmp_home, recursive = TRUE)
  }, add = TRUE)

  Sys.setenv(HOME = tmp_home)
  writeLines(
    c(
      "# DataSpace credentials",
      "machine dataspace.cavd.org # production",
      "login",
      "  # user login",
      "  user@example.org # my login",
      "password secret # my password",
      "  # machine dataspace.cavd.org login stale@example.org password old"
    ),
    getNetrcPath()
  )

  expect_equal(DataSpaceR:::getUserEmail(url, NULL), "user@example.org")
})

test_that("`getNetrc`", {
  expect_match(DataSpaceR:::getNetrc(NULL, NULL), "netrc")
  expect_is(DataSpaceR:::getNetrc("user", "password"), "character")

  assign("labkey.netrc.file", "/there/.netrc", envir = .GlobalEnv)
  expect_equal(DataSpaceR:::getNetrc(NULL, NULL), "/there/.netrc")
  suppressWarnings(rm("labkey.netrc.file", envir = .GlobalEnv))
})

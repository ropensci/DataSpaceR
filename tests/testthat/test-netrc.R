context("netrc")

test_that("`writeNetrc`", {
  temp <- tempfile()
  netrcFile <- try(
    writeNetrc("fake@email.org", "fakePwd", netrcFile = temp),
    silent = TRUE
  )

  expect_is(netrcFile, "character")
  expect_equal(netrcFile, temp)
  expect_true(file.exists(netrcFile))
  expect_match(
    readLines(temp),
    "machine dataspace.cavd.org login fake@email.org password fakePwd"
  )
  expect_error(
    writeNetrc("fake@email.org", "fakePwd", netrcFile = temp),
    "Set `overwrite=TRUE` if you'd like to overwrite."
  )
})

test_that("`checkNetrc`", {
  netrcFile <- try(
    checkNetrc(),
    silent = TRUE
  )

  expect_is(netrcFile, "character")
  expect_true(file.exists(netrcFile))
  expect_message(checkNetrc(), "it looks valid")

  assign("labkey.netrc.file", "/there/.netrc", envir = .GlobalEnv)
  expect_error(DataSpaceR:::checkNetrc(), "There is no netrc file.")
  suppressWarnings(rm("labkey.netrc.file", envir = .GlobalEnv))
})

test_that("`readNetrc` handles comments and whitespace", {
  temp <- tempfile()
  on.exit(unlink(temp), add = TRUE)

  writeLines(
    c(
      "# Leading comment mentioning machine, login, and password",
      "  # Indented comment mentioning login",
      "\t# Tab-indented comment",
      "machine\tdataspace.cavd.org # inline server comment",
      "login",
      "  # comment between keyword and value",
      "  fake@email.org # my login",
      "password my#secret # inline password comment",
      "  # machine dataspace.cavd.org login old@email.org password oldPwd"
    ),
    temp
  )

  parsed <- DataSpaceR:::readNetrc(temp)
  expect_equal(nrow(parsed), 1L)
  expect_equal(parsed$machine, "dataspace.cavd.org")
  expect_equal(parsed$login, "fake@email.org")
  expect_equal(parsed$password, "my#secret")

  writeLines(c("# only comments", "   # indented comment"), temp)
  empty_parsed <- DataSpaceR:::readNetrc(temp)
  expect_equal(nrow(empty_parsed), 0L)
  expect_named(empty_parsed, c("machine", "login", "password"))
})

test_that("`readNetrc` preserves leading-# values in single and multi-entry files", {
  temp <- tempfile()
  on.exit(unlink(temp), add = TRUE)

  writeLines(
    c(
      "machine dataspace.cavd.org",
      "login fake@email.org",
      "password #secret # inline comment after password"
    ),
    temp
  )

  single_parsed <- DataSpaceR:::readNetrc(temp)
  expect_equal(nrow(single_parsed), 1L)
  expect_equal(single_parsed$machine, "dataspace.cavd.org")
  expect_equal(single_parsed$login, "fake@email.org")
  expect_equal(single_parsed$password, "#secret")

  writeLines(
    c(
      "machine dataspace.cavd.org login fake@email.org password #secret",
      "machine other.example.org login other@email.org password otherPwd"
    ),
    temp
  )

  multi_parsed <- DataSpaceR:::readNetrc(temp)
  expect_equal(nrow(multi_parsed), 2L)
  expect_equal(multi_parsed$machine, c("dataspace.cavd.org", "other.example.org"))
  expect_equal(multi_parsed$login, c("fake@email.org", "other@email.org"))
  expect_equal(multi_parsed$password, c("#secret", "otherPwd"))
})

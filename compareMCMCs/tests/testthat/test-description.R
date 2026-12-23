test_that("DESCRIPTION declares dependency on R >= 4.1.0 for pipe and lambda syntax", {
  desc_path <- testthat::test_path("..", "..", "DESCRIPTION")
  if (!file.exists(desc_path)) {
    desc_path <- system.file("DESCRIPTION", package = "compareMCMCs")
  }
  expect_true(nzchar(desc_path) && file.exists(desc_path))

  depends_raw <- read.dcf(desc_path, fields = "Depends")[1, "Depends"]
  expect_false(is.na(depends_raw))

  deps <- trimws(strsplit(depends_raw, ",", fixed = TRUE)[[1]])
  r_dep <- deps[grepl("^R(\\s|$|\\()", deps)]
  expect_length(r_dep, 1L)
  if (length(r_dep) != 1L) {
    return()
  }

  match <- regexec("^R\\s*\\((>=|>)\\s*([0-9]+([.-][0-9]+)*)\\)$", r_dep)
  parts <- regmatches(r_dep, match)[[1]]
  expect_true(length(parts) >= 3L)
  if (length(parts) < 3L) {
    return()
  }

  op <- parts[2]
  ver <- package_version(parts[3])
  min_ver <- package_version("4.1.0")
  if (op == ">=") {
    expect_gte(ver, min_ver)
  } else {
    expect_gt(ver, min_ver)
  }
})

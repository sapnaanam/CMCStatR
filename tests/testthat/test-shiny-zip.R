test_that("results ZIP preserves nested files without an external utility", {
  withr::local_envvar(c(R_ZIPCMD = "", PATH = ""))
  root <- withr::local_tempdir(pattern = "CMCStatR results ")
  dir.create(file.path(root, "figures", "nested"), recursive = TRUE)
  members <- c("table.txt", "figures/nested/main.svg")
  writeLines("numeric results", file.path(root, members[1L]))
  writeLines("<svg/>", file.path(root, members[2L]))
  archive <- tempfile(fileext = ".zip")
  withr::defer(unlink(archive))
  before <- getwd()

  CMCStatR:::.cmc_zip_results(root, archive)
  expect_identical(getwd(), before)
  expect_identical(sort(zip::zip_list(archive)$filename), sort(members))

  # Reusing an output path must replace the previous archive.
  unlink(file.path(root, members[1L]))
  writeLines("<svg>updated</svg>", file.path(root, members[2L]))
  CMCStatR:::.cmc_zip_results(root, archive)
  expect_identical(getwd(), before)
  expect_identical(zip::zip_list(archive)$filename, members[2L])
  extracted <- withr::local_tempdir()
  zip::unzip(archive, exdir = extracted)
  expect_identical(unname(tools::md5sum(file.path(extracted, members[2L]))),
                   unname(tools::md5sum(file.path(root, members[2L]))))
})

test_that("results ZIP gives a clear error when it cannot be written", {
  root <- withr::local_tempdir()
  archive <- file.path(root, "missing", "results.zip")
  expect_error(CMCStatR:::.cmc_zip_results(root, archive), "no export files")
  writeLines("results", file.path(root, "results.txt"))
  expect_error(CMCStatR:::.cmc_zip_results(root, archive), "Cannot create the results ZIP")
  expect_false(file.exists(archive))
})

test_that("Drive root is pinned by id, not looked up by name", {
  expect_equal(getOption("aelectoral2.drive_root_id"), "18XMeTFSdhJvjvo3qyzEtOb8lM0s7cNCl")
})

test_that("fetch_remote_data downloads from the pinned root", {
  skip_if_no_drive()
  old <- options(aelectoral2.cache_dir = tempfile("cache"))
  on.exit(options(old))
  f <- fetch_remote_data("pm_24.rda", entidad = "son", subfolder = "alianzas")
  expect_true(file.exists(f))
})

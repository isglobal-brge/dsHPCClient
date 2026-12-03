test_that("private status strips extras and rejects inconsistent states and errors", {
  good <- list(state = "FINISHED", is_done = TRUE,
    error = NA_character_, private_path = "/private/patient")
  expect_named(dsHPCClient:::.ds_private_status(good), c("state", "is_done", "error"))
  for (state in c("finished", "NEW_STATE", "/private/patient")) {
    bad <- good; bad$state <- state
    expect_error(dsHPCClient:::.ds_private_status(bad), "Invalid private status")
  }
  bad <- good; bad$is_done <- FALSE
  expect_error(dsHPCClient:::.ds_private_status(bad), "Invalid private status")
  bad <- good; bad$error <- "/private/patient"
  expect_error(dsHPCClient:::.ds_private_status(bad), "Invalid private status")
})

test_that("status turns malformed private responses into generic per-site errors", {
  testthat::local_mocked_bindings(datashield.aggregate = function(conns, expr) {
    list(site = list(state = "/private/patient", is_done = TRUE))
  }, .package = "DSI")
  expect_warning(result <- ds.hpc.status(list(site = 1), "workflow"), "site")
  expect_length(result$per_site, 0L)
  expect_identical(attr(result$per_site, "ds_errors")$site, "Remote dsHPC request failed.")
})

test_that("wait rejects unbounded or malformed time parameters before contacting a site", {
  for (value in list(Inf, NA_real_, NaN, -1, "1", c(1, 2))) {
    expect_error(ds.hpc.wait(list(site = 1), "workflow", timeout = value), "finite")
    expect_error(ds.hpc.wait(list(site = 1), "workflow", poll_interval = value), "finite")
  }
  expect_error(ds.hpc.wait(list(), "workflow"), "Connections")
})

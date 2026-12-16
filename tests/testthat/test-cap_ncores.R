test_that("cap_ncores uses the job's vCPU when no ncores is asked for", {
  expect_equal(cap_ncores(NULL, allotment = "4", verbose = FALSE), 4L)
})

test_that("cap_ncores lowers a request above the job's vCPU and keeps one below it", {
  expect_equal(cap_ncores(16, allotment = "4", verbose = FALSE), 4L)
  expect_equal(cap_ncores(2, allotment = "4", verbose = FALSE), 2L)
})

test_that("cap_ncores keeps a serial run serial unless ncores is asked for", {
  expect_equal(cap_ncores(NULL, allotment = "4", dispatcher = "local_serial", verbose = FALSE), 1L)
  expect_equal(cap_ncores(8, allotment = "4", dispatcher = "local_serial", verbose = FALSE), 4L)
})

test_that("cap_ncores leaves ncores as given when no allotment is stated", {
  expect_null(cap_ncores(NULL, allotment = "", verbose = FALSE))
  expect_equal(cap_ncores(8, allotment = "", verbose = FALSE), 8)
})

test_that("cap_ncores refuses an ncores that is not a positive whole number", {
  for(bad in list(0, -1, NA, 2.5, c(2, 8), "all")) {
    expect_error(cap_ncores(bad, allotment = "4", verbose = FALSE), "ncores")
  }
})

test_that("cap_ncores refuses an allotment that is not a positive whole number", {
  for(bad in c("four", "0", "4.5", "-2", " 4")) {
    expect_error(cap_ncores(NULL, allotment = bad, verbose = FALSE), "COMPUTE_TASK_VCPU")
  }
})

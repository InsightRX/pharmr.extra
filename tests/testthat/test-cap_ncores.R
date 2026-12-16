test_that("cap_ncores uses the job's vCPU when no ncores is asked for", {
  expect_equal(cap_ncores(NULL, allotment = "4", verbose = FALSE), 4L)
})

test_that("cap_ncores lowers a request above the job's vCPU and keeps one below it", {
  expect_equal(cap_ncores(16, allotment = "4", verbose = FALSE), 4L)
  expect_equal(cap_ncores(2, allotment = "4", verbose = FALSE), 2L)
})

test_that("cap_ncores runs one fit at a time when no allotment is stated", {
  expect_equal(cap_ncores(NULL, allotment = "", verbose = FALSE), 1L)
  expect_equal(cap_ncores(8, allotment = "", verbose = FALSE), 1L)
})

test_that("cap_ncores refuses an allotment that is not a positive whole number", {
  expect_error(cap_ncores(NULL, allotment = "four", verbose = FALSE), "COMPUTE_TASK_VCPU")
  expect_error(cap_ncores(NULL, allotment = "0", verbose = FALSE), "COMPUTE_TASK_VCPU")
})

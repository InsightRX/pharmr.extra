# run_sim()'s progress lines ----------------------------------------------------

test_that("format_duration covers seconds, minutes and hours", {
  expect_equal(format_duration(0.2), "<1 s")
  expect_equal(format_duration(8.4), "8 s")
  expect_equal(format_duration(59.7), "1 min 0 s")
  expect_equal(format_duration(65), "1 min 5 s")
  expect_equal(format_duration(7380), "2 h 3 min")
})

test_that("report_regimen_done prints any label as it is", {
  started <- proc.time()[["elapsed"]]
  line <- function(label) {
    cli::ansi_strip(conditionMessage(
      expect_message(report_regimen_done(2, 21, label, started))
    ))
  }
  expect_match(line("q8w {CLX} x0.1"), "[2/21] q8w {CLX} x0.1 (", fixed = TRUE)
  expect_match(line(factor("b", levels = c("a", "b"))), "[2/21] b (", fixed = TRUE)
  expect_match(line(0.5), "[2/21] 0.5 (", fixed = TRUE)
})

## Runs the NONMEM regimen loop with every Pharmpy and NONMEM step mocked.
.run_two_regimens <- function(verbose) {
  local_mocked_bindings(
    build_nonmem_sim_model = function(...) list(code = "$PROBLEM fake"),
    add_sim_row_data_to_regimens = function(regimens, sim_model) regimens,
    run_nlme = function(...) {
      structure(list(), tables = list(simtab = data.frame(ID = 1, TIME = 0)))
    },
    add_sim_row_index = function(tab, ...) tab
  )
  dat <- rbind(
    transform(.sim_dat(), .regimen = "q4w"), transform(.sim_dat(), .regimen = "q8w")
  )
  model <- structure(
    list(code = "$PROBLEM fake", dataset = .sim_dat()),
    class = "pharmpy.model.model.Model"
  )
  messages <- character()
  out <- withCallingHandlers(
    run_sim(model = model, data = dat, tool = "nonmem", verbose = verbose),
    message = function(m) {
      messages <<- c(messages, cli::ansi_strip(conditionMessage(m)))
      invokeRestart("muffleMessage")
    }
  )
  list(out = out, messages = messages)
}

test_that("run_sim counts the regimens as they finish", {
  res <- .run_two_regimens(verbose = TRUE)
  expect_equal(res$out$regimen_label, c("q4w", "q8w"))
  progress <- grep("Simulating|/2]", res$messages, value = TRUE)
  expect_length(progress, 3)
  expect_match(progress[1], "Simulating 2 regimens", fixed = TRUE)
  expect_match(progress[2], "[1/2] q4w (", fixed = TRUE)
  expect_match(progress[3], "[2/2] q8w (", fixed = TRUE)
})

test_that("run_sim prints nothing under verbose = FALSE", {
  expect_length(.run_two_regimens(verbose = FALSE)$messages, 0)
})

test_that("only the $INPUT column warning is silenced, and only inside the call", {
  skip_if_pharmpy_not_available()
  warnings <- reticulate::import("warnings")
  warn <- function(text) warnings$warn(text)
  columns <- "There are more columns in $INPUT than in the dataset"
  shown <- reticulate::py_capture_output(type = "stderr", {
    with(warnings$catch_warnings(), {
      warnings$simplefilter("always")
      value <- without_input_column_warning({ warn(columns); 5 })
      without_input_column_warning(warn("something else"))
      try(without_input_column_warning(stop("failed")), silent = TRUE)
      warn("filters are back")
      warn(columns)
    })
  })
  expect_equal(value, 5)
  expect_match(shown, "something else", fixed = TRUE)
  ## Once: the one raised outside the call, after the last marker.
  expect_match(shown, "filters are back.*There are more columns")
  expect_length(gregexpr("There are more columns", shown)[[1]], 1)
})

test_that("run_sim_nlmixr reports regimens and keeps the order of factor labels", {
  skip_if_not_installed("rxode2")
  code <- "sim_model <- function() {
  ini({
    POP_CL <- 5
    eta.cl ~ 0.09
    add_err <- 0.001
  })
  model({
    CL <- POP_CL * exp(eta.cl)
    d/dt(A_CENTRAL) <- -CL / 50 * A_CENTRAL
    IPRED <- A_CENTRAL / 50
    Y <- IPRED
    Y ~ add(add_err)
  })
}"
  dat <- do.call(rbind, lapply(c("B", "A"), function(label) {
    transform(.sim_dat(), CMT = 1, .regimen = label)
  }))
  ## "B" comes first in the data and second in the levels
  dat$.regimen <- factor(dat$.regimen, levels = c("A", "B"))
  messages <- testthat::capture_messages(
    out <- run_sim_nlmixr(data = dat, model_code = code, seed = 1, verbose = TRUE)
  )
  expect_type(out$regimen_label, "character")
  expect_equal(unique(out$regimen_label), c("B", "A"))
  expect_match(paste(messages, collapse = ""), "\\[1/2\\] B \\(.*\\[2/2\\] A \\(")
})

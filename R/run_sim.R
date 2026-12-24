#' Run simulations
#'
#' @inheritParams run_nlme
#' @param id base run id (default a random `sim_*`). NONMEM only: nlmixr2
#' simulations are solved in memory and write no run folders, so `id` does
#' nothing there. Each regimen is run in its own subfolder `id/regimen_<i>`
#' (`<i>` = 1-based regimen index), so regimens don't overwrite each other's
#' output. Under `uncertainty_engine = "replicates"` each draw gets a folder of
#' its own too, `id/uncertainty_<r>/regimen_<i>` (`<r>` = 1-based replicate
#' index), so every replicate's NONMEM artifacts can be inspected afterwards
#' and concurrent replicates cannot clobber each other.
#' @param model either a Pharmpy model object, or a filename (for a model
#' with NONMEM model code). If the latter, `run_sim()` will attempt to load the
#' model into Pharmpy first.
#' @param fit a Pharmpy modelfit object.
#' @param data a NONMEM-format data.frame to use as the simulation dataset.
#' Typically the output of [create_sim_dataset()]. If `NULL`, the dataset
#' attached to `model` is used as-is.
#' @param n_iterations number of iterations of the entire simulation to
#' perform. The dataset for the simulation will stay the same between each
#' iterations.
#' @param n_uncertainty number of parameter sets to draw from the fit's
#' covariance matrix to propagate parameter uncertainty. If `NULL` (default)
#' or `0`, the point estimates are used and no uncertainty is propagated. If a
#' positive integer, the point estimate is omitted and `n_uncertainty`
#' parameter sets are sampled instead; one simulation is run per draw with its
#' thetas/omegas/sigmas updated, so a total of `n_iterations * n_uncertainty`
#' simulations are performed. Requires a `fit` object carrying a covariance
#' matrix (i.e. the model was run with a `$COVARIANCE` step or SIR). When set,
#' the output gains a `.uncertainty` column counting the replicate (1-based).
#'
#' Only parameters present in the covariance matrix are resampled; any other
#' estimated parameters are held at their point estimates and a warning lists
#' them. This matters for nlmixr2 fits in particular: the default nlmixr2
#' covariance step reports uncertainty only for the population fixed effects,
#' so residual and random-effect variance parameters (SIGMA, OMEGA/IIV) are
#' held fixed. For full uncertainty on those, use a bootstrap
#' (`nlmixr2est::bootstrapFit()`). NONMEM `$COVARIANCE` typically covers all
#' parameters, so all are resampled.
#'
#' Every replicate is simulated with the **same** `seed` (common random
#' numbers), so the sequence of standard normal deviates behind the simulated
#' ETAs and residuals is identical across draws and the only thing that varies
#' between replicates is the parameter vector. This is what makes a percentile
#' computed per replicate a clean estimate of parameter uncertainty; with a
#' different seed per replicate the spread across replicates would also contain
#' the Monte-Carlo noise of re-simulating a fresh set of subjects each time.
#' Use `n_iterations` if you want extra random variability *within* a
#' replicate. Note this holds for `uncertainty_engine = "replicates"` only —
#' see `uncertainty_engine` below for why NWPRI cannot do it, and why it is
#' nonetheless the default.
#'
#' This is the same idea as NONMEM's own `$PRIOR NWPRI` +
#' `$SIMULATION ... TRUE=PRIOR`, which is available directly as
#' `uncertainty_engine = "nwpri"` (see below). The two are checked against each
#' other in `tests/testthat/test-run_sim-nwpri.R`. Aggregates agree closely: over 1000
#' draws from the same fit, means and standard deviations of the fixed effects
#' match to within 0.3% and 3%, those of the variance parameters to within 5%
#' and 8%, and the resulting 90% uncertainty interval on the predicted profile
#' to within 7%. Two differences are structural rather than numerical: NWPRI
#' draws OMEGA and SIGMA from (right-skewed) inverse-Wishart distributions
#' whereas the draws here come from a single truncated multivariate normal, and
#' NWPRI treats the THETA, OMEGA and SIGMA priors as independent blocks whereas
#' the draws here keep the THETA-OMEGA and THETA-SIGMA covariances that
#' `$COVARIANCE` reports.
#' @param add_pk_variables calculate basic PK variables: CMAX_OBS, TMAX_OBS,
#' CMIN_OBS, and (when `CL` is in the output table) AUC_SS. AUC_SS is derived
#' per subject as `F * dose / CL`: the subject's last dose in the simulation
#' dataset, times the bioavailability (`F<n>`) of the compartment that dose
#' goes into, divided by the subject's CL. It is then scaled into the
#' units the model reports concentrations in: NONMEM predicts `A(n)/S<n>`, so a
#' model with e.g. `S2 = V2/1000` (mg dosed, ng/mL reported) gets an AUC_SS
#' 1000x that of plain dose/CL. The equivalent rewrite
#' `create_model(scale_observations = )` applies to nlmixr2 models is picked up
#' the same way. See [get_dv_scale_factor()].
#' @param update_table should any existing $TABLE records be removed, and a new
#'  `simtab` be created? This is default. If `FALSE`, it will leave $TABLEs as
#' specifed in the model. However, in the return object, only the first table
#' is returned back. If `FALSE`, the `add_pk_variables` argument will be ignored.
#' @param tool the tool to run the model in, either `nonmem`, or `nlmixr`.
#' @param variables vector of variables to output. If `NULL`, will output
#' default variables `c("ID", "TIME", "DV", "EVID", "PRED")` as well as
#' all variables declared in the NONMEM code.
#' @param path folder in which to create the run folder(s). Each regimen is
#' run in its own subfolder `id/regimen_<i>` (see `id` for the uncertainty
#' layout). If `NULL` (default), the folder is forwarded to [run_nlme()] unset,
#' so `run_nlme()`'s own default applies.
#' @param output_file TODO
#' @param seed TODO
#' @param n_cores number of processes to run uncertainty replicates on
#' (default `1`, i.e. sequential; unchanged behaviour). Values `> 1` spread the
#' `n_uncertainty` replicates over that many worker processes. For
#' `uncertainty_engine = "replicates"` both backends are parallelised: the
#' replicates are prepared in this process (applying the draw needs Pharmpy for
#' NONMEM, rxode2 code generation for nlmixr2) and the workers only run the
#' simulation. Output is identical to a sequential run for the same `seed`,
#' since every replicate is run with the same `seed` and results are
#' reassembled by replicate index. The unit of work is the replicate, not the
#' regimen, so more workers than `n_uncertainty` buys nothing.
#' For `uncertainty_engine = "nwpri"` (NONMEM only) it sets how many NONMEM
#' jobs the subproblems are split over, one per worker process. NONMEM's own
#' RNG produces the draws, so *which* draws you get depends on how the
#' subproblems were chunked: an NWPRI run is only reproducible for a fixed
#' `n_cores`. Note also that a chunk that fails costs `n_uncertainty / n_cores`
#' draws rather than one. Ignored when no uncertainty is requested. The machine's cores are divided over the workers
#' (rxode2's solver threads are capped per worker), so raising `n_cores` does
#' not oversubscribe the CPU.
#' @param uncertainty_engine how `n_uncertainty` parameter uncertainty is
#' propagated. Ignored when no uncertainty is requested.
#'
#' * `"auto"` (default) uses `"nwpri"` where it applies — NONMEM, with
#'   `n_iterations = 1` — and `"replicates"` everywhere else. Naming an engine
#'   explicitly errors rather than falling back, so an explicit request is
#'   never silently overridden; `"auto"` announces which one it picked under
#'   `verbose`.
#' * `"replicates"` draws `n_uncertainty` parameter sets from the fit's
#'   covariance matrix in R and runs one simulation per draw. Works for both
#'   backends.
#' * `"nwpri"` (NONMEM only) hands the job to NONMEM: a `$PRIOR NWPRI` record
#'   built from the fit (see [add_nwpri_prior()]) plus
#'   `$SIMULATION ... TRUE=PRIOR`, so NONMEM draws a new parameter vector per
#'   subproblem. That costs one NONMEM compile for the whole set instead of
#'   one per draw, which for short simulations dominates the run time, so it
#'   is much faster for large `n_uncertainty`. It requires `n_iterations = 1`,
#'   because every NWPRI subproblem redraws the parameters and so cannot
#'   repeat a draw.
#'
#' `"nwpri"` cannot give you common random numbers across draws. NONMEM
#' continues its random sources from subproblem to subproblem and offers no way
#' to rewind them, so each subproblem simulates a *different* set of ETAs and
#' residuals in addition to a different parameter vector. Uncertainty intervals
#' computed over `.uncertainty` from an NWPRI run therefore also contain the
#' Monte-Carlo noise of re-simulating the subjects; make the simulation dataset
#' large enough that this noise is small, or use `"replicates"` when a clean
#' separation matters.
#'
#' The two are **not** statistically interchangeable. Over 1000 draws from the
#' same fit their means and standard deviations agree to within a few percent
#' (see `inst/reports/nwpri-validation.html`), but two differences are
#' structural rather than numerical: NWPRI draws OMEGA and SIGMA from
#' (right-skewed) inverse-Wishart distributions where `"replicates"` draws
#' every parameter from one truncated multivariate normal, and NWPRI treats the
#' THETA, OMEGA and SIGMA priors as independent blocks and therefore discards
#' the THETA-OMEGA and THETA-SIGMA covariances that `$COVARIANCE` reports.
#' Which is preferable is a judgement call — the inverse-Wishart draw is
#' arguably better justified for variance parameters, joint sampling is the one
#' that keeps the full reported covariance — which is why this stays a switch
#' rather than becoming an implementation detail.
#'
#' A third difference matters for uncertainty intervals specifically: NWPRI
#' cannot hold the simulated individuals fixed across draws, where
#' `"replicates"` does (see `n_uncertainty` above, and issue #131). An NWPRI
#' interval over `.uncertainty` therefore also carries the Monte-Carlo noise of
#' re-simulating the subjects. That noise shrinks as the simulation dataset and
#' `n_uncertainty` grow, which is the regime the speed difference makes
#' practical, so NWPRI is nonetheless the default. Use
#' `uncertainty_engine = "replicates"` when a clean separation matters more
#' than run time — small simulation datasets and few draws being the case to
#' watch.
#' @param plev `uncertainty_engine = "nwpri"` only: the probability mass the
#' THETA draws are truncated to, passed to [add_nwpri_prior()].
#' @param keep NONMEM only: a folder to keep a record of what NONMEM ran in.
#' When set, every `run.mod` and `run.lst` under the run folder (see `id`) is
#' copied there at the same relative path once the run has finished, whether
#' it succeeded or aborted, and the run folder is then removed with everything
#' else in it (datasets, output tables, NONMEM's build files). Relative paths
#' resolve against the working directory; the folder may already exist, and
#' only files of the same name are overwritten. A run that aborts before
#' NONMEM writes anything leaves an already existing run folder in place, so
#' an argument error never removes a folder the run did not write to. `NULL`
#' (default) leaves the run folder in place. Ignored by the nlmixr2 backend,
#' which writes no run folders.
#'
#' @returns data.frame with simulation results. Every row carries `.row`, the
#' number of the row in the input dataset it was simulated from (`data`, or
#' the model's dataset when `data` is `NULL`, counted before `run_sim()`
#' splits it by regimen and sorts it), so any column of the input can be
#' joined back exactly with e.g. `data$WT[out$.row]` or
#' `dplyr::left_join(out, dplyr::mutate(data, .row = dplyr::row_number()),
#' by = ".row")`. Joining on `ID`/`TIME`/`EVID` instead is fragile: NONMEM
#' writes its table to 5 significant digits, and these keys need not be unique.
#' On NONMEM with `update_table = TRUE` the row number is carried through the
#' simulation itself: it is added to the simulation dataset as two data items
#' appended to `$INPUT` (`SROWH`, `SROWL`: `.row = SROWH * 10000 + SROWL`, so
#' that both are written exactly at the table's 5 significant digits) and
#' written to the simulation table, so every record NONMEM keeps comes back
#' with its own row number, whatever `$DATA` `IGNORE`/`ACCEPT` filters drop.
#' Those two names are reserved for this; a model that already uses either
#' one falls back to the matching below.
#' Elsewhere (nlmixr2, or a table the model declares under
#' `update_table = FALSE`) `.row` is matched record for record where the
#' output has a row for every input record (on nlmixr2: every record it
#' solves, i.e. all but the dose and reset records, which have no output row).
#' Where it has fewer, the rows are matched on `ID`, `TIME`, `EVID` and `CMT`,
#' and a row without one unambiguous match gets `NA`, with a warning (no
#' warning under `update_table = FALSE`).
#' When `n_uncertainty` is used,
#' the result also carries `n_uncertainty_requested` and `n_uncertainty_kept`
#' attributes: replicates that fail on the nlmixr2 backend are dropped with a
#' warning, so these let a caller detect a short (and potentially biased) set
#' of draws without parsing warnings. On the NONMEM backend a failing replicate
#' aborts the run instead. Under `uncertainty_engine = "nwpri"` a failing
#' *chunk* is dropped with a warning rather than aborting, and the same two
#' attributes report how many draws survived — counted per regimen and
#' reported for the worst one, since chunks are per regimen and the draws only
#' pair across regimens where every regimen kept them.
#'
#' @export
run_sim <- function(
    fit = NULL,
    data = NULL,
    model = NULL,
    id = irxutils::get_random_id("sim_"),
    path = NULL,
    force = FALSE,
    tool = c("auto", "nonmem", "nlmixr2"),
    n_iterations = 1,
    n_uncertainty = NULL,
    variables = NULL,
    add_pk_variables = FALSE,
    output_file = "simtab",
    update_table = TRUE,
    seed = 12345,
    verbose = TRUE,
    ## New arguments go last: `verbose` was the final positional argument
    ## before, and callers passing it positionally would otherwise silently
    ## set `n_cores` instead.
    n_cores = 1,
    uncertainty_engine = c("auto", "replicates", "nwpri"),
    plev = 0.9999,
    keep = NULL
) {

  ## parse arguments
  if(is.null(fit) && is.null(model)) {
    cli::cli_abort("For simulations we need either a `fit` object, or a `model` file (with updated estimates)")
  }
  if(is.null(model)) {
    if(!is.null(attr(fit, "final_model"))) {
      model <- attr(fit, "final_model")
    } else {
      cli::cli_abort("No proper model object available. Need either a `model` object or a `fit` object with a model attached.")
    }
  } else {
    if(inherits(model, "pharmpy.model.model.Model")) {
      if(verbose) cli::cli_alert_info("Supplied `model` is a Pharmpy model object.")
    } else {
      if(verbose) cli::cli_alert_info("Supplied `model` is not a Pharmpy model object. Trying to load in Pharmpy.")
      if(!is.null(data) && inherits(data, "data.frame")) {
        data_file <- tempfile(fileext = ".csv")
        ## Without run_sim()'s own `.regimen`, which is not a valid $INPUT name:
        ## create_model_from_file() would drop it with an alert.
        model_data <- as.data.frame(data)
        model_data[[".regimen"]] <- NULL
        write.csv(model_data, data_file, quote = F, row.names = F)
        model <- create_model_from_file(model_file = model, data = data_file)
      } else {
        model <- create_model_from_file(model_file = model)
      }
      if(inherits(model, "pharmpy.model.model.Model")) {
        if(verbose) cli::cli_alert_info("Model successfully imported as Pharmpy model object.")
      } else {
        cli::cli_abort("Could not load model into Pharmpy. Please check supplied model object or model code.")
      }
    }
  }
  tool <- match.arg(tool)
  if(tool == "auto") {
    tool <- get_tool_from_model(model)
    if(tool == "nlmixr") tool <- "nlmixr2"
  }
  if(! tool %in% c("nonmem", "nlmixr2")) {
    cli::cli_abort("Unsupported simulation tool: {tool}.")
  }

  ## How the model scales the observation compartment, so AUC_SS (dose/CL)
  ## comes out in the same units as the simulated concentrations. Resolved
  ## once here: it depends on the model only, and every path that computes PK
  ## variables -- in this process or in a worker -- needs the same number.
  dv_scale <- 1
  ## Likewise the compartment a dose record without a CMT goes into, which
  ## decides the bioavailability AUC_SS applies to it.
  default_dose_cmt <- 1
  if(tool == "nonmem" && add_pk_variables && update_table) {
    dv_scale <- get_dv_scale_factor(model, verbose = verbose)
    default_dose_cmt <- get_default_dose_compartment(model$code)
  }

  ## `keep`: copy the control streams and listings out of the run folder and
  ## remove it. Checked here, with the other arguments, so a bad `keep` errors
  ## before anything runs -- but only *armed* further down, once the run itself
  ## is about to start: the handler removes the run folder, so arming it up
  ## here would have an argument error below remove a pre-existing `id` folder
  ## this call never wrote to.
  keep_staging <- NULL
  if(!is.null(keep)) {
    keep_staging <- file.path(path %||% getwd(), id)
    keep <- validate_keep_folder(
      keep, staging = keep_staging, base = path %||% getwd()
    )
  }

  ## Check `data` here rather than only inside the engine: parallel uncertainty
  ## replicates never reach the engine in this process, so an unusable `data`
  ## would otherwise surface as N worker failures instead of one clear message.
  validate_sim_data(data)

  ## Validate uncertainty request. Treat NULL/0 as "no uncertainty" (point
  ## estimate). Sampling from the covariance matrix needs a `fit` object; a
  ## bare model carries no covariance.
  if(!is.null(n_uncertainty)) {
    n_num <- suppressWarnings(as.numeric(n_uncertainty))
    ## Reject (rather than silently truncate) fractional / non-numeric input so
    ## e.g. `0.5` does not quietly collapse to a point-estimate run. Bound above
    ## by the integer range too: `as.integer()` returns NA past that, which would
    ## later blow up in `seq_len()`.
    if(length(n_num) != 1 || is.na(n_num) || n_num < 0 ||
       n_num != round(n_num) || n_num > .Machine$integer.max) {
      cli::cli_abort("`n_uncertainty` must be a non-negative integer (<= {(.Machine$integer.max)}) or NULL.")
    }
    n_uncertainty <- as.integer(n_num)
    if(n_uncertainty == 0) n_uncertainty <- NULL
  }
  if(!is.null(n_uncertainty)) {
    if(is.null(fit) || is.null(fit$covariance_matrix) ||
       is.null(fit$parameter_estimates)) {
      cli::cli_abort(c(
        "`n_uncertainty` simulation needs a `fit` object with a covariance matrix.",
        i = "Run the model with a {.code $COVARIANCE} step (or SIR) so parameter uncertainty can be sampled."
      ))
    }
  }

  ## Which uncertainty engine. Only meaningful when uncertainty was asked for,
  ## so an engine set on a point-estimate run is simply unused.
  ##
  ## `"auto"` (the default) prefers NWPRI, which is the faster engine by a wide
  ## margin — one NONMEM compile for the whole set of draws instead of one per
  ## draw, measured at 37x for 1000 draws of a small model (#134) — and falls
  ## back to `"replicates"` wherever NWPRI cannot be used. Asking for an engine
  ## by name still errors rather than falling back, so an explicit request is
  ## never silently overridden.
  uncertainty_engine <- match.arg(uncertainty_engine)
  if(uncertainty_engine == "auto") {
    uncertainty_engine <- resolve_uncertainty_engine(
      tool = tool, n_iterations = n_iterations,
      verbose = verbose && !is.null(n_uncertainty)
    )
  }
  use_nwpri <- !is.null(n_uncertainty) && uncertainty_engine == "nwpri"
  if(use_nwpri) {
    if(tool != "nonmem") {
      cli::cli_abort(c(
        "{.code uncertainty_engine = \"nwpri\"} is a NONMEM feature.",
        x = "This simulation runs in {.val {tool}}.",
        i = "Use {.code uncertainty_engine = \"replicates\"} instead."
      ))
    }
    if(n_iterations != 1) {
      cli::cli_abort(c(
        "{.code uncertainty_engine = \"nwpri\"} requires {.code n_iterations = 1}.",
        x = "Got {.code n_iterations = {n_iterations}}.",
        i = "NONMEM redraws the parameters for every {.code $SIMULATION} \\
             subproblem under {.code TRUE=PRIOR}, so a subproblem cannot repeat \\
             a draw with fresh residual variability; raise {.arg n_uncertainty} \\
             instead."
      ))
    }
  }

  ## Engine: run one full simulation (all regimens, `n_iterations` subproblems)
  ## for a given model and seed. Captures the remaining arguments lexically.
  ## `model`/`seed` vary between uncertainty replicates.
  run_sim_engine <- function(model, seed, verbose = TRUE) {
  input_data <- model$dataset

  ## Engine dispatch: nlmixr2 simulations go through rxode2::rxSolve()
  ## directly. Pharmpy-driven nlmixr simulation needs the same pyreadr
  ## dependency that blocks the fitter, and rxSolve avoids the round-trip.
  ## Parallel uncertainty replicates bypass this engine and call
  ## run_sim_nlmixr() from a worker (see make_nlmixr_replicate_fn()), so keep
  ## the two argument lists in step.
  if(tool == "nlmixr2") {
    return(run_sim_nlmixr(
      fit = fit,
      data = data,
      model = model,
      id = id,
      path = path,
      n_iterations = n_iterations,
      variables = variables,
      add_pk_variables = add_pk_variables,
      output_file = output_file,
      seed = seed,
      verbose = verbose
    ))
  }

  ## Resolve the simulation dataset and split it into per-regimen jobs. Each
  ## regimen is run in its own run folder (`id/regimen_<i>`) so regimens don't
  ## overwrite each other's output. Numeric indexing avoids sanitizing user
  ## labels that may contain spaces NONMEM cannot handle in `$DATA` paths.
  regimens <- resolve_sim_regimens(
    data, input_data, default_dose_cmt = default_dose_cmt, verbose = verbose
  )

  ## Turn the model into a simulation-only model, with the requested $TABLE.
  ## Built once rather than once per regimen: it depends on the model, the seed
  ## and the requested variables, none of which vary between regimens. This is
  ## the Pharmpy half of the run, and the only half the parallel replicate path
  ## keeps in the parent process (see prepare_nonmem_replicate_specs()).
  sim_model <- build_nonmem_sim_model(
    model        = model,
    seed         = seed,
    n_iterations = n_iterations,
    update_table = update_table,
    variables    = variables,
    output_file  = output_file,
    verbose      = verbose
  )
  ## The input row numbers go into the datasets where the model reads them.
  regimens <- add_sim_row_data_to_regimens(regimens, sim_model)

  ## Loop over regimens to simulate.
  comb <- list()
  n_regimens <- length(regimens)
  if(verbose) cli::cli_alert_info("Simulating {n_regimens} regimen{?s}")
  for(reg in regimens) {
    reg_label <- reg$label
    id_i <- file.path(id, paste0("regimen_", reg$index))
    started <- proc.time()[["elapsed"]]

    ## NWPRI engine: NONMEM draws the parameters itself, so there is no
    ## per-replicate model to build and no run_nlme() call — the finished
    ## control stream is chunked over its own run folders instead. It writes
    ## its own dataset per run folder, so the temp copy below is skipped.
    if(use_nwpri) {
      comb[[reg_label]] <- run_nwpri_regimen_tables(
        sim_model        = sim_model,
        sim_data_regimen = reg$data,
        reg_label        = reg_label,
        id               = id_i,
        path             = path %||% getwd(),
        n_uncertainty    = n_uncertainty,
        seed             = seed,
        nmfe             = nwpri_nmfe,
        update_table     = update_table,
        add_pk_variables = add_pk_variables,
        dv_scale         = dv_scale,
        regimen_for_pk   = reg$regimen_for_pk,
        n_cores          = n_cores,
        force            = TRUE,
        verbose          = verbose
      )
      if(verbose) report_regimen_done(reg$index, n_regimens, reg_label, started)
      next
    }

    ## Update dataset (in safe way, avoiding pharmr::set_dataset)
    new_dataset_file <- tempfile(pattern = "data", fileext = ".csv")
    write.csv(reg$data, new_dataset_file, quote = F, row.names = F)

    ## Forward `path` only when set, so run_nlme()'s own default applies
    ## otherwise (decoupled from any getwd() default here).
    nlme_args <- list(
      model = sim_model,
      data = new_dataset_file,
      id = id_i,
      force = TRUE,
      copy_dataset = TRUE,
      auto_stack_encounters = FALSE,
      verbose = FALSE
    )
    if(!is.null(path)) nlme_args$path <- path
    results <- do.call(run_nlme, nlme_args)

    ## Detect silent NONMEM failures: pharmpy/run_nlme do not raise when a
    ## simulation produces no output table, so we check here and surface the
    ## .lst error before the next regimen overwrites the run folder.
    res_tables <- attr(results, "tables")
    sim_tab <- if(length(res_tables) > 0) res_tables[[1]] else NULL
    if(is.null(sim_tab) || nrow(sim_tab) == 0) {
      abort_on_failed_sim(
        regimen_label = reg_label,
        fit_folder = attr(results, "fit_folder") %||%
          file.path(path %||% getwd(), id_i)
      )
    }

    ## post-processing
    if(update_table && n_iterations > 1) {
      attr(results, "tables")[[output_file]] <- tag_sim_subproblems(
        tab = attr(results, "tables")[[output_file]],
        file = file.path(
          attr(results, "fit_folder") %||% file.path(path %||% getwd(), id_i),
          output_file
        ),
        n_iterations = n_iterations
      )
    }
    if(update_table && add_pk_variables) {
      ## The dosing regimen comes from the simulation dataset so AUC_SS can be
      ## computed in calc_pk_variables (needs regimen$dose).
      attr(results, "tables")[[output_file]] <- calc_pk_variables(
        data = attr(results, "tables")[[output_file]],
        regimen = reg$regimen_for_pk,
        dv_scale = dv_scale
      )
    }

    ## grab table, return
    comb[[reg_label]] <- attr(results, "tables")
    if(verbose) report_regimen_done(reg$index, n_regimens, reg_label, started)

  }

  ## combine back down to single data.frame again
  out <- lapply(regimens, function(reg) {
    tables <- comb[[reg$label]]
    simtab <- names(tables)[1]
    if(!is.null(simtab) && !is.null(tables[[simtab]])) {
      ## `.row` (see add_sim_row_index()): only warn about rows it cannot
      ## match in a table run_sim() wrote itself. A table the model declares
      ## (`update_table = FALSE`) may legitimately be FIRSTONLY or leave out ID.
      return(
        tables[[simtab]] |>
          add_sim_row_index(reg$row_map, warn = update_table) |>
          dplyr::mutate(regimen_label = reg$label)
      )
    } else {
      cli::cli_warn("Simulation for {reg$label} did not output any results.")
      return(data.frame())
    }
  }) |>
    dplyr::bind_rows()
  
  if(verbose) cli::cli_alert_success("Done")
  out
  } ## end run_sim_engine

  ## Arm `keep` (see the check up top): everything below this point runs the
  ## simulation, so a run that aborts part-way still keeps the listings NONMEM
  ## managed to write, while an argument error above leaves the run folder
  ## alone. `keep_created` records whether the run folder is this run's to
  ## remove; an already existing one is only removed once a control stream or
  ## listing of this run has been written into it. Nothing to do for nlmixr2,
  ## which writes no run folders.
  if(!is.null(keep) && tool == "nonmem") {
    keep_created <- !dir.exists(keep_staging)
    ## What an already existing run folder held before this run wrote anything,
    ## so a run that falls over early cannot have those files pass for its own.
    keep_before <- record_snapshot(keep_staging)
    on.exit(
      keep_nonmem_record(
        keep_staging, keep, created = keep_created, before = keep_before
      ),
      add = TRUE
    )
  }

  ## No uncertainty: single pass with point estimates (unchanged behaviour)
  if(is.null(n_uncertainty)) {
    return(run_sim_engine(model, seed, verbose = verbose))
  }

  n_cores <- resolve_n_cores(n_cores)

  ## NWPRI engine: build the prior once, then let the regimen loop chunk it.
  ## Like the replicate loop below, the workers only write a control stream and
  ## call nmfe and never touch Pharmpy — so `nmfe` is resolved here, in the
  ## parent, while Python is still reachable. What differs is the unit of work:
  ## NWPRI splits one job's subproblems over the workers, the replicate loop
  ## gives each worker whole draws of its own.
  if(use_nwpri) {
    nwpri_nmfe <- get_nmfe_location(verbose = verbose)
    if(verbose) {
      cli::cli_alert_info(
        "Building {.code $PRIOR NWPRI} record from the fit's covariance matrix"
      )
    }
    model <- add_nwpri_prior(model, fit, plev = plev)
    out <- run_sim_engine(model, seed, verbose = verbose)
    if(nrow(out) == 0 || !".uncertainty" %in% names(out)) {
      cli::cli_abort("The NWPRI simulation produced no uncertainty draws.")
    }
    ## Per regimen, not over the concatenation: each regimen is chunked
    ## separately, so regimen A losing chunk 1 and regimen B losing chunk 2
    ## would still cover 1..n between them and hide both failures. The draws
    ## are only paired across regimens where every regimen kept them, so the
    ## worst regimen is what the count has to report.
    n_kept <- nwpri_draws_kept(out)
    attr(out, "n_uncertainty_requested") <- n_uncertainty
    attr(out, "n_uncertainty_kept") <- n_kept
    if(verbose) {
      cli::cli_alert_success("Done ({n_kept}/{n_uncertainty} NWPRI draw{?s})")
    }
    return(out)
  }

  ## Uncertainty: draw `n_uncertainty` parameter sets from the covariance
  ## matrix and run one simulation per draw, each with updated
  ## thetas/omegas/sigmas and tagged with a 1-based `.uncertainty` index.
  ## The point estimate is intentionally omitted.
  if(verbose) {
    cli::cli_alert_info("Sampling {n_uncertainty} parameter set{?s} from covariance matrix")
  }
  draws <- sample_uncertainty_parameters(
    model = model,
    parameter_estimates = fit$parameter_estimates,
    covariance_matrix = fit$covariance_matrix,
    n = n_uncertainty,
    seed = seed
  )

  ## Everything below counts replicates off the draws that came back rather
  ## than off `n_uncertainty`: the two agree, but only the draws index `draws`,
  ## and a short set is worth surviving as a warned-about short result rather
  ## than as a subscript error.
  n_replicates <- nrow(draws)

  ## Warn (once, regardless of `verbose`) about estimated parameters the
  ## covariance matrix does not cover: these are held at their point estimates,
  ## so their uncertainty is not propagated. Common for nlmixr2 fits, whose
  ## default covariance step omits variance parameters (SIGMA, OMEGA/IIV).
  pe_names <- names(fit$parameter_estimates)
  if(is.null(pe_names) && inherits(fit$parameter_estimates, "python.builtin.object")) {
    pe_names <- names(reticulate::py_to_r(fit$parameter_estimates))
  }
  held_fixed <- setdiff(pe_names, names(draws))
  if(length(held_fixed) > 0) {
    cli::cli_warn(c(
      "!" = "Covariance matrix does not cover all estimated parameters; \\
             {length(held_fixed)} parameter{?s} held at point estimate{?s} \\
             (uncertainty not propagated).",
      "i" = "Held fixed: {held_fixed}",
      "i" = "nlmixr2 fits often omit variance parameters (SIGMA, OMEGA/IIV) \\
             from the covariance step; use {.fn nlmixr2est::bootstrapFit} for \\
             full uncertainty on those."
    ))
  }

  ## Common random numbers: every replicate runs with the *same* `seed`, so the
  ## only thing that differs between replicates is the parameter draw. Both
  ## backends generate ETA/EPS by scaling standard normal deviates, so a shared
  ## seed means a shared sequence of deviates and therefore the same simulated
  ## individuals (up to the draw's own OMEGA/SIGMA) in every replicate. That is
  ## what makes a percentile computed per replicate a clean estimate of
  ## parameter uncertainty: without it, the spread across replicates also
  ## carries the Monte-Carlo noise of re-simulating a fresh set of subjects
  ## each time. Use `n_iterations` (subproblems within a replicate) to add
  ## fresh random variability on purpose. See issue #131.
  ##
  ## Replicates are otherwise independent (own draw, combined only at the end),
  ## so they can be spread over worker processes. Both backends do that by
  ## preparing the replicates in this process -- where Python is reachable --
  ## and handing the workers only plain R data: rendered nlmixr2 code for
  ## rxode2, a prepared run folder for NONMEM (see #127 and #129).
  ##
  ## Preparing a NONMEM replicate means writing its control stream and dataset
  ## into `id/uncertainty_<r>/regimen_<i>`, a folder per replicate rather than
  ## the shared `id/regimen_<i>` this used to reuse for every draw: concurrent
  ## replicates would clobber each other's run.mod, dataset and output tables,
  ## and sequential ones simply overwrote them.
  if(tool == "nonmem") {
    ## Resolved here, in the parent, for the same reason: locating nmfe goes
    ## through the Pharmpy configuration.
    nmfe <- get_nmfe_location(verbose = verbose)
    regimens <- resolve_sim_regimens(
      data, model$dataset, default_dose_cmt = default_dose_cmt,
      verbose = verbose
    )
    ctx <- prepare_nonmem_replicate_context(
      model        = model,
      draws        = draws,
      regimens     = regimens,
      ## The *same* seed for every replicate, deliberately: see the note on
      ## common random numbers at the top of this block.
      seed         = seed,
      n_iterations = n_iterations,
      update_table = update_table,
      variables    = variables,
      output_file  = output_file,
      verbose      = verbose
    )
    on.exit(unlink(ctx$dataset_files), add = TRUE)
    prepare_spec <- function(r) {
      prepare_nonmem_replicate_spec(
        ctx = ctx, draw = draws[r, , drop = FALSE], index = r,
        id = id, path = path %||% getwd()
      )
    }
    ## Only the workers need every spec to exist before the first run: each one
    ## is a run folder plus a full copy of the simulation dataset per regimen,
    ## so a few hundred draws is a lot of scratch to write up front. The
    ## sequential path below prepares each replicate right before running it.
    if(n_cores > 1L) {
      if(verbose) {
        cli::cli_alert_info("Preparing {n_replicates} replicate run folder{?s}")
      }
      specs <- lapply(seq_len(n_replicates), prepare_spec)
    }
    replicate_fn <- make_nonmem_replicate_fn(
      nmfe             = nmfe,
      n_iterations     = n_iterations,
      update_table     = update_table,
      add_pk_variables = add_pk_variables,
      dv_scale         = dv_scale
    )
  } else if(n_cores > 1L) {
    ## Render every replicate's model here, in the parent: applying a draw is a
    ## Pharmpy (Python) operation and the resulting model object cannot cross a
    ## process boundary, but the nlmixr2 code it renders to (a string) can.
    ## Regenerated rather than read from the cached `nlmixr_code` attribute,
    ## which still holds the point estimates -- but through
    ## `rerender_nlmixr_code()`, which puts the observation scaling that
    ## attribute carries back into the regenerated code.
    if(verbose) {
      cli::cli_alert_info("Preparing {n_replicates} replicate model{?s}")
    }
    specs <- lapply(seq_len(n_replicates), function(r) {
      m <- pharmr::set_initial_estimates(
        model, inits = as.list(draws[r, , drop = FALSE])
      )
      list(index = r, code = rerender_nlmixr_code(model, m), seed = seed)
    })
    ## Resolve the dataset in the parent for the same reason (it is identical
    ## across replicates, so this also avoids re-reading it per worker).
    ## Through `resolve_nlmixr_data()`, exactly as the sequential path does via
    ## run_sim_nlmixr(): the worker only ever sees `model_code` and this frame,
    ## never the model, so `model$dataset` here would silently simulate the
    ## model-build dataset whenever run_nlme() was given an explicit `data =`
    ## (the fitted dataset lives on `attr(model, "original_data")`). That made
    ## the same `run_sim()` call return different results at `n_cores > 1` than
    ## at `n_cores = 1` — the #136 bug, on the path its fix missed.
    replicate_fn <- make_nlmixr_replicate_fn(
      data = resolve_nlmixr_data(model, data),
      n_iterations = n_iterations,
      variables = variables,
      add_pk_variables = add_pk_variables,
      output_file = output_file
    )
  }

  if(n_cores > 1L) {
    if(verbose) {
      cli::cli_alert_info(
        "Running {n_replicates} uncertainty replicate{?s} on {n_cores} core{?s}"
      )
    }
    replicates <- parallel_lapply(specs, replicate_fn, n_cores = n_cores)
    ## Same rule as the sequential path below: a NONMEM replicate failure is
    ## usually systematic, so it takes the run down rather than quietly
    ## shortening the set of draws. Here it can only be applied after the fact,
    ## the other workers having run already.
    if(tool == "nonmem") abort_on_failed_replicates(replicates)
  } else {
    pb <- NULL
    if(verbose) {
      ## `.auto_close = FALSE` plus `progress_try()` on every call that drives
      ## the bar: cli implements progress bars on top of its status-bar stack,
      ## so an unbalanced `cli_process_done()` anywhere below us (in a
      ## dependency, or in user code called from one) pops *our* entry, and
      ## cli then indexes the emptied stack -- "subscript out of bounds". With
      ## `.auto_close = TRUE` that surfaces from a deferred `on.exit()` clause
      ## in this frame, i.e. *after* every replicate has already run, turning a
      ## finished simulation into an error and returning nothing to the caller.
      ## The bar is cosmetic; it must never be able to fail the run. See #137.
      pb <- progress_try(cli::cli_progress_bar(
        "Uncertainty replicates", total = n_replicates,
        .auto_close = FALSE, .envir = environment()
      ))
      ## Backstop for the paths that leave this frame without reaching the
      ## explicit close below (an abort from a replicate, a caller's
      ## interrupt). Only when we actually own a bar: with `pb = NULL` this
      ## would close whatever sits on top of cli's stack, which is the very
      ## bug this guards against.
      if(!is.null(pb)) {
        on.exit(progress_try(cli::cli_progress_done(id = pb)), add = TRUE)
      }
    }
    replicates <- lapply(seq_len(n_replicates), function(r) {
      ## Prepare this NONMEM replicate's run folders, then run it exactly as a
      ## worker would; only the nlmixr2 backend builds its replicate model
      ## inside the captured call.
      res <- if(tool == "nonmem") {
        replicate_fn(prepare_spec(r))
      } else {
        run_captured(r, function() {
          inits <- as.list(draws[r, , drop = FALSE])
          m <- pharmr::set_initial_estimates(model, inits = inits)
          ## Regenerate the nlmixr2 code from the updated estimates: the
          ## cached `nlmixr_code` attribute still holds the point estimates,
          ## and leaving it in place would make run_sim_nlmixr() silently
          ## simulate those on every replicate. Replaced rather than cleared,
          ## so the observation scaling it carries is re-applied to the draw
          ## instead of being dropped with it.
          attr(m, "nlmixr_code") <- rerender_nlmixr_code(model, m)
          ## The *same* seed for every replicate, deliberately: see the note on
          ## common random numbers at the top of this block.
          ## `verbose = FALSE` + `suppressMessages()`: the engine's per-regimen
          ## alerts would tear down and redraw the progress bar on every
          ## replicate, and the worker path silences them the same way.
          suppressMessages(run_sim_engine(m, seed, verbose = FALSE))
        })
      }
      if(tool == "nonmem" && inherits(res$result, "condition")) {
        ## Pre-parallel behaviour, kept deliberately: NONMEM replicate failures
        ## are typically systematic (licence, no output table, clobbered run
        ## folder), so carrying on would burn the remaining replicates only to
        ## return a silently truncated set of draws.
        if(!is.null(pb)) progress_try(cli::cli_progress_done(id = pb))
        emit_replicate_warnings(r, res$warnings)
        cli::cli_abort("Uncertainty replicate {r} failed.", parent = res$result)
      }
      ## Emit as we go: a sequential run of a slow backend should not stay
      ## quiet about a misbehaving replicate until the last one has finished.
      emit_replicate_warnings(r, res$warnings)
      res$warnings <- list()
      if(!is.null(pb)) progress_try(cli::cli_progress_update(id = pb))
      res
    })
    if(!is.null(pb)) progress_try(cli::cli_progress_done(id = pb))
  }

  ## Assemble by replicate index (not by completion order) so `.uncertainty`
  ## stays 1-based and ordered, and re-emit whatever the replicates raised:
  ## worker processes have no console of their own.
  out <- lapply(replicates, function(repl) {
    emit_replicate_warnings(repl$index, repl$warnings)
    res <- repl$result
    if(inherits(res, "condition")) {
      ## Drop the failed replicate rather than aborting the whole run.
      msg <- conditionMessage(res)
      cli::cli_warn("Uncertainty replicate {repl$index} failed ({msg}); omitted.")
      return(NULL)
    }
    if(is.null(res) || nrow(res) == 0) {
      ## Surface dropped replicates so a short result set is not mistaken for a
      ## complete `1:n_uncertainty` run.
      cli::cli_warn(
        "Uncertainty replicate {repl$index} produced no simulation output; omitted."
      )
      return(NULL)
    }
    res[[".uncertainty"]] <- repl$index
    res
  }) |>
    dplyr::bind_rows()

  if(nrow(out) == 0) {
    cli::cli_abort(c(
      "All {n_uncertainty} uncertainty replicate{?s} failed; no simulation output.",
      i = "See the warnings above for the individual failures."
    ))
  }

  ## Record how many replicates actually survived, so callers can detect a
  ## short result set programmatically instead of having to scrape warnings.
  n_kept <- length(unique(out[[".uncertainty"]]))
  attr(out, "n_uncertainty_requested") <- n_uncertainty
  attr(out, "n_uncertainty_kept") <- n_kept
  if(n_kept < n_uncertainty) {
    cli::cli_warn(c(
      "Only {n_kept} of {n_uncertainty} uncertainty replicate{?s} produced output.",
      i = "Replicates that fail tend to be the extreme parameter draws, so \
           intervals computed over {.field .uncertainty} may be too narrow.",
      i = "The counts are on the result as the {.field n_uncertainty_kept} and \
           {.field n_uncertainty_requested} attributes."
    ))
  }
  if(verbose) {
    cli::cli_alert_success("Done ({n_kept}/{n_uncertainty} uncertainty replicate{?s})")
  }
  out
}

#' Check that a supplied simulation dataset is usable
#'
#' @param data candidate simulation dataset; `NULL` means "use the dataset
#' attached to the model" and is accepted.
#'
#' @returns `NULL`, invisibly. Called for its side effect of aborting.
#' @noRd
validate_sim_data <- function(data) {
  if(!is.null(data) && !inherits(data, "data.frame")) {
    cli::cli_abort(
      c("`data` must be a data.frame (typically the output of {.fn create_sim_dataset}).",
        x = "Got an object of class {.cls {class(data)}}.",
        i = "To build a simulation dataset from a file or model, use {.fn create_sim_dataset} first.")
    )
  }
  invisible(NULL)
}

#' Build the worker function for parallel nlmixr2 uncertainty replicates
#'
#' A factory rather than an inline closure: the closure is serialised to the
#' worker together with its enclosing environment, and `run_sim()`'s own frame
#' holds the Pharmpy `model`/`fit` (Python objects that must not be sent to a
#' worker). Closing over this factory's frame instead keeps only plain R data.
#'
#' @param data resolved simulation dataset (identical for every replicate).
#' @inheritParams run_sim
#'
#' @returns a function taking one replicate spec (`index`, `code`, `seed`) and
#' returning the `run_captured()` envelope for it.
#' @noRd
make_nlmixr_replicate_fn <- function(
    data,
    n_iterations,
    variables,
    add_pk_variables,
    output_file
) {
  force(data)
  force(n_iterations)
  force(variables)
  force(add_pk_variables)
  force(output_file)
  function(spec) {
    run_captured(spec$index, function() {
      suppressMessages(run_sim_nlmixr(
        data = data,
        model_code = spec$code,
        n_iterations = n_iterations,
        variables = variables,
        add_pk_variables = add_pk_variables,
        output_file = output_file,
        seed = spec$seed,
        verbose = FALSE
      ))
    })
  }
}

#' Sample parameter vectors from a fit's covariance matrix
#'
#' Draws `n` parameter sets from a multivariate normal defined by the fit's
#' point estimates (means) and covariance matrix, for propagating parameter
#' uncertainty into simulations.
#'
#' We call `pharmpy.modeling.sample_parameters_from_covariance_matrix()`
#' directly rather than [pharmr::sample_parameters_from_covariance_matrix()]:
#' the pharmr wrapper coerces `parameter_estimates` to a Python `dict`, but
#' pharmpy (>= 2) requires a `pd.Series` (it indexes on `.index`) and raises
#' `'dict' object has no attribute 'index'` otherwise.
#'
#' @param model a Pharmpy model object.
#' @param parameter_estimates named numeric vector (or pandas Series) of
#' parameter point estimates, used as sampling means.
#' @param covariance_matrix parameter uncertainty covariance matrix, as an R
#' matrix/data.frame (row/column names = parameter names) or a pandas
#' DataFrame.
#' @param n number of parameter sets to draw.
#' @param seed random seed.
#'
#' @returns a data.frame with one sampled parameter set per row and one column
#' per parameter (columns follow the covariance matrix's parameters).
#' @noRd
sample_uncertainty_parameters <- function(
    model,
    parameter_estimates,
    covariance_matrix,
    n,
    seed
) {
  pd   <- reticulate::import("pandas", convert = FALSE)
  pmod <- reticulate::import("pharmpy.modeling", convert = FALSE)

  ## Normalise inputs to plain R structures; they may arrive as pandas objects
  ## (via reticulate auto-conversion off) or as native R vectors/data.frames.
  to_r <- function(x) {
    if(inherits(x, "python.builtin.object")) reticulate::py_to_r(x) else x
  }
  pe        <- to_r(parameter_estimates)
  pe_names  <- names(pe)
  pe_vals   <- as.numeric(pe)
  if(is.null(pe_names)) {
    cli::cli_abort("`parameter_estimates` must be a named vector/Series of parameters.")
  }

  cov_mat <- as.matrix(to_r(covariance_matrix))
  storage.mode(cov_mat) <- "double"
  cov_names <- colnames(cov_mat)
  if(is.null(cov_names)) {
    cli::cli_abort("`covariance_matrix` must have parameter names as row/column names.")
  }
  ## Align rows to columns before stripping names for pharmpy. A pandas
  ## DataFrame round-tripped through py_to_r keeps column names but may drop
  ## matching row names; and an R matrix could arrive with rows in a different
  ## order than columns. Either would silently mislabel the covariance (rows
  ## carry one parameter's variance but get another's name), so mirror when
  ## row names are absent, reorder when they are a permutation, and abort when
  ## they disagree as a set.
  row_names <- rownames(cov_mat)
  if(is.null(row_names)) {
    rownames(cov_mat) <- cov_names
  } else if(!setequal(row_names, cov_names)) {
    cli::cli_abort("`covariance_matrix` row and column names must reference the same parameters.")
  } else if(!identical(row_names, cov_names)) {
    cov_mat <- cov_mat[cov_names, , drop = FALSE]
  }

  ## pharmpy requires the means and the covariance matrix to span the same
  ## parameters. A covariance matrix often covers only the parameters that were
  ## estimated with a standard error (e.g. fixed effects), so restrict the
  ## means to the covariance parameters. Unsampled parameters keep the model's
  ## current estimates.
  missing_means <- setdiff(cov_names, pe_names)
  if(length(missing_means) > 0) {
    cli::cli_abort(c(
      "Covariance matrix references parameters absent from `parameter_estimates`.",
      x = "Missing: {missing_means}"
    ))
  }
  pe_vals  <- pe_vals[match(cov_names, pe_names)]
  pe_names <- cov_names

  pe_s   <- pd$Series(reticulate::np_array(pe_vals), index = as.list(pe_names))
  cov_df <- pd$DataFrame(
    reticulate::np_array(cov_mat),
    index   = as.list(cov_names),
    columns = as.list(cov_names)
  )

  draws <- pmod$sample_parameters_from_covariance_matrix(
    model,
    pe_s,
    cov_df,
    n    = as.integer(n),
    seed = as.integer(seed)
  )
  draws <- as.data.frame(reticulate::py_to_r(draws))
  ## Drop the residual pandas index metadata py_to_r leaves behind, so the
  ## result is a plain R data.frame (two identical draws compare equal).
  attr(draws, "pandas.index") <- NULL
  rownames(draws) <- NULL
  draws
}

#' Calculate some basic PK variables from simulated or observed data
#'
#' AUC_SS is derived per subject as `F * dose / CL`, from the subject's last
#' dose in `regimen`, the bioavailability of the compartment that dose goes
#' into, and the subject's `CL`, then scaled by `dv_scale`.
#'
#' @param data data.frame in NONMEM format
#' @param regimen dosing regimen as a list with a `dose` element, used to
#' derive AUC_SS from the last dose. When it also has an `id` element (the
#' subject each dose belongs to) AUC_SS uses each subject's own last dose,
#' otherwise the last dose overall is used for every subject. An optional `cmt`
#' element gives the compartment each dose goes into, which decides the
#' bioavailability that applies (where absent, the regimen's `default_cmt`,
#' else compartment 1), and an optional `time` element the dose time, at which
#' that bioavailability is taken.
#' `NULL` skips AUC_SS.
#' A `time` element is also what CMIN_OBS uses to assign observations to
#' dosing intervals; without it the dose records (`EVID` 1 or 4) in `data`
#' are used, if there are any.
#' @param dv_scale multiplier putting `dose / CL` into the units the model
#' reports concentrations in, i.e. `V / S<n>` for the observation compartment
#' (see [get_dv_scale_factor()]). `1` (the default) is the usual
#' `S<n> = V` case.
#' @param bioavailability named character vector mapping a dose compartment
#' (number or name, as in the `CMT` of the dose records) to the column in
#' `data` holding the bioavailability for that compartment. `NULL` (the
#' default) maps compartment `n` to a column `F<n>` (as NONMEM names them, in
#' either case) where `data` has one. Doses into a compartment without a
#' bioavailability column are taken as fully bioavailable.
#'
#' @returns data.frame
calc_pk_variables <- function(
    data,
    regimen = NULL,
    dv_scale = 1,
    bioavailability = NULL
) {

  ## A scaling that cannot be used is no reason to drop AUC_SS altogether:
  ## fall back to the unscaled dose/CL, as before.
  if(length(dv_scale) != 1 || !is.numeric(dv_scale) || is.na(dv_scale) ||
     !is.finite(dv_scale) || dv_scale <= 0) {
    dv_scale <- 1
  }

  if(!is.null(data)) {
    ## Per subject, and per simulation iteration where there are several:
    ## nlmixr2 repeats every ID in each iteration (`sim.id`), NONMEM in each
    ## subproblem (`.subproblem`, see tag_sim_subproblems()).
    keys <- c("ID", intersect(c("sim.id", ".subproblem"), names(data)))

    ## Find cmax/tmax for each subject
    data <- data |>
      dplyr::group_by(dplyr::across(dplyr::all_of(keys))) |>
      dplyr::mutate(CMAX_OBS = max(.data$DV)) |>
      dplyr::mutate(TMAX_OBS = .data$TIME[match(.data$CMAX_OBS[1], .data$DV)][1])

    ## Find Cmin for each subject, over the dosing interval holding the
    ## subject's last observation.
    if(all(c("ID", "EVID") %in% names(data))) {
      cmin_data <- cmin_per_subject(data, regimen, keys = keys)
      data <- dplyr::left_join(data, cmin_data, by = keys)
    } else {
      cli::cli_alert_info("Skipping Cmin calculation, some required columns not in output data.")
    }

    ## Add AUC_SS as F * dose / CL, if we're simulating a specific regimen.
    ## Scaled by `dv_scale` so it lands in the units the model reports
    ## concentrations in: NONMEM predicts `A(n)/S<n>`, so a model with
    ## e.g. `S2 = V2/1000` reports concentrations (and therefore AUCs) 1000x
    ## the plain amount/volume units that dose/CL is in.
    if(!is.null(regimen) && "CL" %in% names(data)) {
      last_dose <- last_dose_per_subject(regimen, data)
      if(!is.null(last_dose) && any(!is.na(last_dose$dose) & last_dose$dose > 0)) {
        f <- bioavailability_for_doses(data, last_dose$cmt, bioavailability)
        ## The bioavailability that applied to the last dose, not whatever F
        ## is on each output row: F can change over time (a time-varying
        ## covariate, say), and AUC_SS is the exposure that dose delivers.
        f <- f[rows_at_last_dose(data, last_dose$time)]
        auc_ss <- last_dose$dose * f * dv_scale / data$CL
        auc_ss[is.na(last_dose$dose) | last_dose$dose <= 0] <- NA_real_
        data$AUC_SS <- auc_ss
      } else {
        cli::cli_warn("Could not calculate AUCss, last dose could not be identified.")
      }
    }
  }

  data
}

#' Cmin over the dosing interval holding each subject's last observation
#'
#' Observations are assigned to dosing intervals by time rather than by
#' counting the dose records in `data`: the NONMEM simulation table holds the
#' dose records, but nlmixr2's output only has observation rows, so counting
#' would put every observation before the first dose.
#'
#' Only the occasion of the last observation counts (see `time_segments()`),
#' for both the doses and the observations. Where `data` holds the dose and
#' reset records the occasions are counted from its rows, as they come;
#' an observation-only table takes them from the regimen: by position where
#' it has one row per observation record of the simulation dataset, else
#' from the occasion start times.
#'
#' @param data the table CMIN_OBS is added to, with `ID`, `TIME`, `DV` and
#' `EVID`.
#' @param regimen list with `time` and optionally `id`, `occasion` and
#' `occasion_start` (see `sim_regimen_doses()`), or `NULL` to take the dose
#' times from the dose records in `data`.
#' @param keys columns identifying a subject's profile: `ID`, plus `sim.id`
#' or `.subproblem` when a simulation has several iterations.
#'
#' @returns data.frame with the `keys` and `CMIN_OBS`, one row per profile
#' with observations. `CMIN_OBS` is `NA` where the last observation precedes
#' the occasion's first dose, as there is no dosing interval to take it over.
#' @noRd
cmin_per_subject <- function(data, regimen = NULL, keys = "ID") {
  data <- as.data.frame(dplyr::ungroup(data))
  suppressWarnings(data$.time <- as.numeric(data$TIME))
  ## The regimen's tables, indexed by subject once rather than searched for
  ## every profile.
  all_doses <- regimen_dose_times(regimen)
  has_dose_occasions <- !is.null(all_doses) && !all(is.na(all_doses$occasion))
  doses_for <- index_by_id(all_doses)
  starts_for <- index_by_id(regimen_occasion_starts(regimen))
  obs_occasions <- regimen$obs_occasion
  if(!is.null(obs_occasions)) {
    obs_occasions$id <- ifelse(is.na(obs_occasions$id), NA_character_,
                               canonical_key(obs_occasions$id))
  }
  obs_occasions_for <- index_by_id(obs_occasions)
  profile <- do.call(paste, c(data[, keys, drop = FALSE], sep = "\r"))
  rows <- split(seq_len(nrow(data)), factor(profile, levels = unique(profile)))
  cmin <- vapply(rows, function(i) {
    d <- data[i, , drop = FALSE]
    is_obs <- d$EVID %in% 0 & !is.na(d$DV)
    if(!any(is_obs)) return(NA_real_)
    id <- canonical_key(d$ID[1])
    starts <- starts_for(id)
    occasion <- profile_occasions(d, starts, obs_occasions_for(id)$occasion)
    last <- occasion[max(which(is_obs))]
    own_doses <- d$EVID %in% c(1, 4)
    doses <- doses_for(id)
    ## A regimen that does not say which occasion a dose belongs to cannot
    ## pick the last occasion's: the table's own dose records can, else the
    ## regimen's doses from the reset opening that occasion on, or from the
    ## last time its dose times restart.
    no_occasions <- !is.null(all_doses) && !has_dose_occasions &&
      max(occasion) > 1
    use_regimen <- !is.null(all_doses) && !(no_occasions && any(own_doses))
    dose_times <- if(use_regimen) {
      sel <- rep(TRUE, nrow(doses))
      if(has_dose_occasions) {
        ## the regimen numbers each subject's occasions once; a table that
        ## repeats them (subproblems it could not tell apart) wraps around
        n_occ <- max(doses$occasion, starts$occasion, 1L, na.rm = TRUE)
        sel <- doses$occasion %in% ((last - 1L) %% n_occ + 1L)
      }
      times <- doses$time[sel]
      if(no_occasions) {
        resets <- d$EVID %in% c(3, 4) & occasion == last
        times <- if(any(resets)) {
          ## from the reset that opens the last occasion on
          times[times >= min(d$.time[resets])]
        } else {
          ## the last run of dose times that does not go back in time
          segment <- time_segments(times)
          times[segment == max(segment, 0L)]
        }
      }
      times
    } else {
      own <- d[own_doses & occasion == last, , drop = FALSE]
      suppressWarnings(as.numeric(expand_addl_doses(own)$TIME))
    }
    in_last <- is_obs & occasion == last
    time <- d$.time[in_last]
    ## number of doses given at or before each observation
    interval <- findInterval(time, sort(unique(dose_times[!is.na(dose_times)])))
    k <- interval[which.max(time)]
    if(length(k) == 0 || k == 0) return(NA_real_)
    min(as.numeric(d$DV[in_last][interval == k]))
  }, numeric(1))
  ## one row per profile with observations
  first <- vapply(rows, `[`, integer(1), 1)
  has_obs <- vapply(rows, function(i) any(data$EVID[i] %in% 0 & !is.na(data$DV[i])),
                    logical(1))
  out <- data[first[has_obs], keys, drop = FALSE]
  out$CMIN_OBS <- unname(cmin[has_obs])
  rownames(out) <- NULL
  out
}

#' Look up the rows of a regimen table by subject
#'
#' @param x data.frame with a character `id` column (`NA` for rows that apply
#' to every subject), or `NULL`.
#'
#' @returns a function of one canonical subject ID returning that subject's
#' rows of `x` (the rows for every subject first), in their original order.
#' @noRd
index_by_id <- function(x) {
  if(is.null(x)) return(function(id) NULL)
  for_all <- x[is.na(x$id), , drop = FALSE]
  per_id <- split(x[!is.na(x$id), , drop = FALSE], x$id[!is.na(x$id)])
  function(id) {
    own <- per_id[[id]]
    if(is.null(own)) for_all else if(nrow(for_all) == 0) own else rbind(for_all, own)
  }
}

#' The occasion of every row of one profile
#'
#' @param d the rows of one subject's profile, in table order, with `.time`.
#' @param starts that subject's `data.frame(id = , occasion = , time = )`
#' occasion start times from the regimen (no rows for none).
#' @param obs_occasion the occasion of each of that subject's observation
#' records in the simulation dataset, in order, or `NULL`.
#'
#' @returns integer vector, one element per row of `d`.
#' @noRd
profile_occasions <- function(d, starts, obs_occasion = NULL) {
  if(any(d$EVID %in% c(1, 3, 4))) {
    ## the table has the events itself
    return(time_segments(d$.time, reset = d$EVID %in% c(3, 4)))
  }
  if(length(obs_occasion) > 0 && length(obs_occasion) == nrow(d)) {
    ## observations only, one row per observation record of the dataset
    return(as.integer(obs_occasion))
  }
  if(nrow(starts) > 1) {
    starts <- starts[order(starts$occasion), , drop = FALSE]
    ## occasions on one running clock; where they restart it (two starting at
    ## the same time, say) the rows' own order tells them apart instead
    if(!is.unsorted(starts$time, strictly = TRUE)) {
      at <- pmax(1L, findInterval(d$.time, starts$time))
      return(as.integer(starts$occasion[at]))
    }
  }
  time_segments(d$.time)
}

#' Dose times from the regimen
#'
#' @param regimen list with `time` and optionally `id` and `occasion`, or
#' `NULL`.
#'
#' @returns `data.frame(id = , time = , occasion = )`, one row per dose (`id`
#' `NA` for a dose that applies to every subject, `occasion` `NA` where the
#' regimen has a single one), or `NULL` without dose times.
#' @noRd
regimen_dose_times <- function(regimen) {
  suppressWarnings(time <- as.numeric(regimen$time))
  n <- length(time)
  if(n == 0) return(NULL)
  per_dose <- function(x) if(!is.null(x) && length(x) == n) x else rep(NA, n)
  id <- per_dose(regimen$id)
  data.frame(
    id = ifelse(is.na(id), NA_character_, canonical_key(id)),
    time = time,
    occasion = as.integer(per_dose(regimen$occasion))
  )[!is.na(time), , drop = FALSE]
}

#' Occasion start times from the regimen
#'
#' @param regimen list with an optional `occasion_start`, or `NULL`.
#'
#' @returns `data.frame(id = , occasion = , time = )`, possibly without rows.
#' @noRd
regimen_occasion_starts <- function(regimen) {
  st <- regimen$occasion_start
  if(is.null(st) || nrow(st) == 0) {
    return(data.frame(id = character(0), occasion = integer(0),
                      time = numeric(0)))
  }
  data.frame(
    id = ifelse(is.na(st$id), NA_character_, canonical_key(st$id)),
    occasion = as.integer(st$occasion),
    time = suppressWarnings(as.numeric(st$time))
  )
}

#' The last dose, its time and the compartment it goes into, for every row of
#' `data`
#'
#' Per subject when `regimen` says which subject each dose belongs to: a
#' regimen whose subjects do not all receive the same dose (a weight-based
#' one, say) would otherwise give every subject the AUC of whichever subject
#' happens to sort last. Falls back to the last dose overall when it does not.
#'
#' @param regimen list with `dose` and optionally `id`, `time` and `cmt`, one
#' element per dose record (see `sim_regimen_doses()`).
#' @param data the table AUC_SS is added to.
#'
#' @returns `list(dose = , time = , cmt = )`, each with one element per row of
#' `data` (`dose` is `NA` for a subject without dose records, `time` is `NA`
#' when `regimen` has no dose times), or `NULL` when no dose could be
#' identified.
#' @noRd
last_dose_per_subject <- function(regimen, data) {
  suppressWarnings(dose <- as.numeric(regimen$dose))
  if(length(dose) == 0) return(NULL)
  per_dose <- function(x, default) {
    if(is.null(x) || length(x) != length(dose)) return(rep(default, length(dose)))
    x
  }
  ## A dose without a compartment goes into the default dose compartment
  ## (`regimen$default_cmt`, compartment 1 unless the model says otherwise)
  ## -- also where the dataset has a CMT column but leaves it
  ## empty for this record, or sets it to 0, which NONMEM and rxode2 read as
  ## "the default dose compartment" too.
  default_cmt <- canonical_key(regimen$default_cmt %||% 1)
  cmt <- canonical_key(per_dose(regimen$cmt, default_cmt))
  cmt[is.na(cmt) | cmt %in% c("", ".", "0")] <- default_cmt
  suppressWarnings(time <- as.numeric(per_dose(regimen$time, NA_real_)))
  id <- regimen$id
  if(!is.null(id) && length(id) == length(dose) && "ID" %in% names(data)) {
    ## Last dose per subject: the latest by dose time (which counts ADDL, so
    ## an earlier record can hold the last dose), dataset order breaking ties
    ## and standing in where there are no times.
    id <- canonical_key(id)
    ord <- order(id, time, seq_along(id), na.last = FALSE)
    last <- ord[!duplicated(id[ord], fromLast = TRUE)]
    idx <- last[match(canonical_key(data$ID), id[last])]
    list(dose = dose[idx], time = time[idx], cmt = cmt[idx])
  } else {
    n <- nrow(data)
    list(
      dose = rep(utils::tail(dose, 1), n),
      time = rep(utils::tail(time, 1), n),
      cmt  = rep(utils::tail(cmt, 1), n)
    )
  }
}

#' A matching key for an ID or compartment
#'
#' Numeric-looking values are keyed by their number, so `"001"`, `"1.0"` and
#' `1` match: the simulation dataset can spell an ID or CMT one way and the
#' NONMEM table or rxSolve output (numeric) another. Anything else is keyed by
#' its trimmed text.
#'
#' @param x vector of IDs or compartments.
#'
#' @returns character vector, same length as `x`.
#' @noRd
canonical_key <- function(x) {
  txt <- trimws(as.character(x))
  suppressWarnings(num <- as.numeric(txt))
  ifelse(is.na(num), txt, as.character(num))
}

#' For every row of `data`, the row that holds its subject's last dose
#'
#' Rows are first split into one subject in one simulated replicate: by
#' `sim.id` where the table has it (nlmixr2), and within that into runs of
#' consecutive rows of one subject. A run ends where `ID` changes, where `TIME`
#' goes back, or where `EVID` goes up at an unchanged `TIME` -- the simulation
#' dataset is sorted by `ID`, `TIME` and descending `EVID`, so within one
#' replicate neither happens, and that is where the next replicate of the same
#' subject starts.
#'
#' Within a run, the row that stands for the dose is the dose record at the
#' last dose time where the table has one (NONMEM tables do). Otherwise
#' (nlmixr2 output has observation rows only) it is the first row at or after
#' that time, since what a dose record sets -- a time-varying covariate, say --
#' is in effect from the dose onwards, and failing that the last row before it.
#'
#' @param data the table AUC_SS is added to.
#' @param time the subject's last dose time, for every row of `data`.
#'
#' @returns integer row index into `data`, one element per row. A row whose
#' last dose time is unknown points at itself.
#' @noRd
rows_at_last_dose <- function(data, time) {
  n <- nrow(data)
  idx <- seq_len(n)
  if(n == 0 || !all(c("ID", "TIME") %in% names(data)) || all(is.na(time))) {
    return(idx)
  }
  ids <- canonical_key(data$ID)
  t <- data$TIME
  evid <- if("EVID" %in% names(data)) data$EVID else rep(0, n)
  is_dose <- evid %in% c(1, 4)
  replicate <- if("sim.id" %in% names(data)) {
    as.character(data[["sim.id"]])
  } else {
    rep("1", n)
  }
  new_run <- c(
    TRUE,
    replicate[-1] != replicate[-n] |
      ids[-1] != ids[-n] |
      t[-1] < t[-n] |
      (t[-1] == t[-n] & evid[-1] > evid[-n])
  )
  new_run[is.na(new_run)] <- FALSE
  for(rows in split(idx, cumsum(new_run))) {
    t_dose <- time[rows[1]]
    if(is.na(t_dose)) next
    at_dose <- rows[is_dose[rows] & t[rows] == t_dose]
    after <- rows[t[rows] >= t_dose]
    idx[rows] <- if(length(at_dose) > 0) {
      utils::tail(at_dose, 1)
    } else if(length(after) > 0) {
      after[1]
    } else {
      utils::tail(rows, 1)
    }
  }
  idx
}

#' Bioavailability of each row's dose
#'
#' @param data the table AUC_SS is added to.
#' @param cmt dose compartment for each row of `data` (character).
#' @param bioavailability named character vector, dose compartment -> column in
#' `data`, or `NULL` for the `F<n>` columns `data` has.
#'
#' @returns numeric vector, one element per row of `data`; `1` where no
#' bioavailability applies.
#' @noRd
bioavailability_for_doses <- function(data, cmt, bioavailability = NULL) {
  if(is.null(bioavailability)) {
    ## NONMEM names are case-insensitive: `f1` is F1 too
    f_cols <- grep("^[Ff][1-9][0-9]*$", names(data), value = TRUE)
    bioavailability <- stats::setNames(f_cols, substring(f_cols, 2))
  }
  names(bioavailability) <- canonical_key(names(bioavailability))
  f <- rep(1, nrow(data))
  for(compartment in intersect(unique(cmt), names(bioavailability))) {
    col <- bioavailability[[compartment]]
    if(!col %in% names(data)) next
    rows <- which(cmt == compartment)
    suppressWarnings(f[rows] <- as.numeric(data[[col]][rows]))
  }
  f
}

#' Create dosing records, given a specified regimen as a data frame with
#' potentially multiple regimens and varying dosing times / doses
#'
#' @param regimen TODO
#' @param data TODO
#' @param n_subjects TODO
#' @param advan TODO
#' 
create_dosing_records <- function(
    regimen,
    data,
    n_subjects,
    advan = NULL
) {
  ids <- unique(data$ID)
  if(length(ids) < n_subjects) {
    ids <- c(ids, max(ids) + 1:(n_subjects-length(ids)))
  }
  if(!is.null(regimen$regimen)) {
    unq_reg <- unique(regimen$regimen)
  } else {
    regimen$regimen <- "regimen 1"
    unq_reg <- "regimen 1"
  }
  ## logic for picking dosing compartments
  cmt_oral <- 1
  cmt_iv <- 2
  if(!is.null(advan)) {
    if(advan %in% c(1, 3, 11)) {
      cmt_iv <- 1
      if(any(regimen$route %in% c("oral", "im", "sc"))) {
        cli::cli_abort("The model structure does not support oral, im, or sc dosing, only iv.")
      }
    }
  }
  ## validate per columns early so we get a clear error before looping
  if (!is.null(regimen$per)) {
    per_cols <- unique(regimen$per[!is.na(regimen$per)])
    missing_per <- per_cols[!per_cols %in% names(data)]
    if (length(missing_per) > 0) {
      cli::cli_abort(
        "Column(s) specified in `per` not found in dataset: {missing_per}. \\
         Available columns: {paste(names(data), collapse = ', ')}"
      )
    }
  }
  dose <- data.frame(
    ID = 1,
    TIME = regimen$time,
    AMT = regimen$dose,
    EVID = 1,
    MDV = 1,
    DV = 0,
    CMT = 1,
    .regimen = regimen$regimen
  )
  if(is.null(regimen$t_inf)) regimen$t_inf <- 0
  dose$RATE <- 0
  dose$RATE[regimen$t_inf != 0] <- dose$AMT[regimen$t_inf != 0] / regimen$t_inf[regimen$t_inf != 0]
  dose <- dose |>
    dplyr::mutate(CMT = dplyr::case_when(
      regimen$route %in% c("oral", "sc", "im") ~ cmt_oral, # logic for picking dosing cmt
      regimen$route %in% c("iv", "bolus", "infusion") ~ cmt_iv,
      .default = 1
    ))
  dose_df <- lapply(1:n_subjects, function(i) {
    d <- dose |>
      dplyr::mutate(ID = ids[i])
    ## scale AMT (and RATE) by per-subject covariate when `per` is specified
    if (!is.null(regimen$per)) {
      per_vals <- regimen$per
      non_na <- !is.na(per_vals)
      if (any(non_na)) {
        for (col in unique(per_vals[non_na])) {
          subj_vals <- data[data$ID == ids[i], col, drop = TRUE]
          cov_val <- subj_vals[!is.na(subj_vals)][1]
          rows <- non_na & per_vals == col
          d$AMT[rows] <- d$AMT[rows] * cov_val
          ## recompute RATE for any infusion rows that were scaled
          inf_rows <- rows & regimen$t_inf != 0
          if (any(inf_rows)) {
            d$RATE[inf_rows] <- d$AMT[inf_rows] / regimen$t_inf[inf_rows]
          }
        }
      }
    }
    d
  }) |>
    dplyr::bind_rows()
  dose_df
}

#' Create observation records, given a specified t_obs vector
#'
#' @param data simulation dataset (dose records), with at least `ID`, `EVID`
#'   and `.regimen` columns. Its first observation `CMT` (subject 1) is used
#'   as the observation compartment when present.
#' @param t_obs numeric vector of observation times.
#' @param n_subjects number of subjects to create observation records for.
#' @param model Pharmpy model object, used to determine the observation
#'   compartment when `data` does not provide one.
#'
#' @returns data.frame of observation records, one set of `t_obs` per subject
#'   and regimen.
create_obs_records <- function(
    data,
    t_obs,
    n_subjects,
    model
) {
  ids <- unique(data$ID)
  if(length(ids) < n_subjects) {
    ids <- c(ids, max(ids) + 1:(n_subjects-length(ids)))
  }
  unq_reg <- unique(data[[".regimen"]])
  ## create a template row
  ## first try pull CMT from data. if not available in data, try based on ADVAN
  if("MDV" %in% names(data)) {
    cmt <- data |>
      dplyr::filter(.data$ID == 1 & .data$EVID == 0 & .data$MDV == 0) |> 
      dplyr::slice(1) |>
      dplyr::pull("CMT")
  } else {
    cmt <- data |>
      dplyr::filter(.data$ID == 1 & .data$EVID == 0) |> 
      dplyr::slice(1) |>
      dplyr::pull("CMT")
  }
  if(is.null(cmt) || is.na(cmt) || length(cmt) == 0) {
    cmt <- get_obs_compartment(model)
  }
  obs <- data.frame(
    ID = 1,
    TIME = t_obs,
    AMT = 0,
    EVID = 0,
    MDV = 0,
    DV = 0,
    CMT = cmt,
    RATE = 0
  )
  ## extend single sampling design to multiple subjects
  obs_df <- lapply(1:n_subjects, function(i) {
    obs |>
      dplyr::mutate(ID = ids[i])
  }) |>
    dplyr::bind_rows()
  ## extend to multiple regimens, if needed
  obs_df <- lapply(1:length(unq_reg), function(i) {
    obs_df |>
      dplyr::mutate(.regimen = unq_reg[i])
  }) |>
    dplyr::bind_rows()
  obs_df
}

match_type <- function(x, reference, cols = c("AMT", "RATE", "DV")) {
  for(key in cols) {
    if(inherits(reference[[key]], "character")) {
      x[[key]] <- as.character(x[[key]])
    }
  }
  x
}

fill_missing <- function(x, default = NA) {
  if (all(is.na(x))) {
    if(inherits(x, "character")) {
      rep(".", length(x))
    } else {
      rep(0, length(x))
    }
  } else {
    x
  }
}

#' Abort with the NONMEM error from .lst when a simulation produced no output
#'
#' @param regimen_label label of the regimen that failed
#' @param fit_folder NONMEM run folder for this regimen
#' @noRd
abort_on_failed_sim <- function(regimen_label, fit_folder) {
  lst_path <- file.path(fit_folder, "run.lst")
  stderr_path <- file.path(fit_folder, "stderr")
  lst <- if(file.exists(lst_path)) readLines(lst_path, warn = FALSE) else character(0)
  err <- if(file.exists(stderr_path)) readLines(stderr_path, warn = FALSE) else character(0)

  ## Try to find a known NONMEM error marker and grab nearby context.
  ## Otherwise fall back to the tail of the .lst file.
  markers <- c(
    "AN ERROR WAS FOUND IN THE CONTROL STATEMENTS",
    "MESSAGE ISSUED FROM NMTRAN",
    "PROGRAM TERMINATED BY OBJ",
    "PRED EXIT CODE",
    "ERROR IN",
    "NUMERICAL DIFFICULTIES"
  )
  marker_hit <- which(stringr::str_detect(lst, paste(markers, collapse = "|")))
  if(length(marker_hit) > 0) {
    first <- marker_hit[1]
    snippet <- lst[seq(first, min(length(lst), first + 25))]
  } else if(length(lst) > 0) {
    snippet <- utils::tail(lst, 30)
  } else {
    snippet <- character(0)
  }

  ## NM-TRAN warnings sit near the top of the listing, so they are usually
  ## not part of the snippet. Surface them separately (skipping any that the
  ## snippet already shows), as they often explain the downstream error.
  warnings <- extract_nmtran_warnings(lst)
  n_more_warnings <- (attr(warnings, "n_total") %||% 0) - length(warnings)
  if(length(snippet) > 0 && length(warnings) > 0) {
    in_snippet <- vapply(
      warnings,
      function(w) any(squish_ws(snippet) == squish_ws(strsplit(w, "\n")[[1]][1])),
      logical(1)
    )
    warnings <- warnings[!in_snippet]
  }

  ## Escape braces so cli/glue doesn't interpret raw NONMEM output as
  ## interpolation expressions.
  esc <- function(x) gsub("}", "}}", gsub("{", "{{", x, fixed = TRUE), fixed = TRUE)

  msg <- c(
    "NONMEM simulation produced no output for regimen {.val {regimen_label}}.",
    i = "Run folder: {.path {fit_folder}}"
  )
  if(length(warnings) > 0) {
    warn_lines <- unlist(strsplit(warnings, "\n"))
    msg <- c(msg, "NM-TRAN warnings (run.lst):", paste0("  ", esc(warn_lines)))
    if(n_more_warnings > 0) {
      msg <- c(
        msg,
        paste0("  ... and ", n_more_warnings, " more warning(s) in run.lst")
      )
    }
  }
  if(length(snippet) > 0) {
    msg <- c(msg, "NONMEM output (run.lst):", paste0("  ", esc(snippet)))
  } else if(length(err) > 0) {
    msg <- c(msg, "NONMEM stderr:", paste0("  ", esc(utils::tail(err, 20))))
  } else {
    msg <- c(msg, x = "No run.lst or stderr found in run folder.")
  }
  cli::cli_abort(msg, class = "pharmr_extra_sim_failed")
}

#' Extract NM-TRAN warnings from a NONMEM listing
#'
#' Collects the `(WARNING n)` and `(DATA WARNING n)` messages that NM-TRAN
#' writes near the top of the listing, before the NONMEM program header.
#' Continuation lines of a message (up to 3) are kept with it. Messages are
#' deduplicated (ignoring whitespace) and capped at `max_warnings`.
#'
#' @param lst character vector with the lines of the listing file
#' @param max_warnings maximum number of warnings to return
#'
#' @returns character vector with one element per warning (continuation lines
#'   joined with `"\\n"`), with attribute `n_total` giving the number of unique
#'   warnings found before capping.
#' @noRd
extract_nmtran_warnings <- function(lst, max_warnings = 10) {
  if(length(lst) == 0) return(character(0))
  ## Only look at the NM-TRAN part, i.e. before the NONMEM program header.
  header <- which(stringr::str_detect(lst, "NONLINEAR MIXED EFFECTS MODEL PROGRAM"))
  if(length(header) > 0) {
    lst <- lst[seq_len(header[1] - 1)]
  }
  pattern <- "^\\s*\\((DATA )?WARNING\\s+\\d+\\)"
  starts <- which(stringr::str_detect(lst, pattern))
  if(length(starts) == 0) return(character(0))
  blocks <- vapply(starts, function(i) {
    block <- trimws(lst[i], which = "right")
    j <- i + 1
    while(
      j <= length(lst) && j <= i + 3 &&
      nzchar(trimws(lst[j])) &&
      !stringr::str_detect(lst[j], pattern) &&
      !stringr::str_detect(lst[j], "^\\s*\\(|^[01]\\S|^\\s*\\$")
    ) {
      block <- c(block, trimws(lst[j], which = "right"))
      j <- j + 1
    }
    paste(trimws(block), collapse = "\n")
  }, character(1))
  blocks <- blocks[!duplicated(squish_ws(blocks))]
  n_total <- length(blocks)
  out <- utils::head(blocks, max_warnings)
  attr(out, "n_total") <- n_total
  out
}

squish_ws <- function(x) gsub("\\s+", " ", trimws(x))

#' Create a dictionary from given specs and default dictionary as fallback
#'
#' @param dictionary named list mapping standard column names (e.g. `ID`,
#'   `TIME`) to the column names used in the dataset.
#' @param default named list with the default mapping, used for any entry not
#'   given in `dictionary`.
#'
#' @returns named list: `default` with the entries in `dictionary` overriding.
parse_data_dictionary <- function(
  dictionary,
  default = list(
    ID = "ID",
    TIME = "TIME",
    DV = "DV",
    EVID = "EVID",
    AMT = "AMT",
    CMT = "CMT",
    MDV = "MDV"
  )
) {
  updated <- default
  updated[names(dictionary)] <- dictionary
  updated
}

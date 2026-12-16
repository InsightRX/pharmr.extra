#' Generic function for running a pharmpy tool, like bootstrap,
#' or modelsearch. A separate function is available for `fit()`
#'
#' @param id model id. Optional. If not specified, will generate random modelfit
#' id. The `id` will be used to create the run folder.
#' @param model Pharmpy model object, preferably created using `create_model()`.
#' @param results TODO
#' @param tool TODO
#' @param folder TODO
#' @param clean if one or more run folders exists for the tool,
#' do we want to remove them first?
#' @param verbose verbose output?
#' @param force TODO
#' @param options list of arguments pass on to `tool` as argument. Documentation
#' for available arguments for each Pharmpy tool can be found here:
#' https://pharmpy.github.io/latest/mfl.html. For `tool = "structsearch"` with
#' `type = "tmdd"`, the pharmr.extra-specific `kd` element (target dissociation
#' constant seed, in concentration units) seeds the QSS candidates' target
#' parameters via [seed_tmdd_results()] and is *not* forwarded to Pharmpy.
#' @param remove_tables if `TRUE` (default), removes all `$TABLE` records from the model
#' before passing it to the Pharmpy tool.
#' @param keep NONMEM only: a folder to keep a record of the search in. When
#' set, the run folder's base fit (`run.mod`, `run.lst`, `final.mod`, `stdout`,
#' `stderr` and the `.ext` / `.shk` / `.cor` / `.cov` files at its root), the tool's own
#' `results.csv` / `results.json` summaries, the `final_<tool>.mod` written
#' here, and the candidate the search settled on (`<tool>N/models/final`, or
#' `models/sim` for `tool = "simulation"`) are copied there at the same relative
#' path once the tool has returned, whether it succeeded or aborted. The run
#' folder is then removed with everything else in it: the datasets and the one
#' folder per candidate fit a search leaves behind. Relative paths resolve
#' against the working directory; the folder may already exist, and only files
#' of the same name are overwritten. A run that aborts before the tool writes
#' anything leaves an already existing run folder in place, base fit and all.
#' `NULL` (default) leaves the run folder in place. Ignored, with a warning,
#' for nlmixr-format models, whose candidate fits are not a NONMEM record.
#' @param uppercase_mfl if `TRUE` (default), uppercases the model's `$INPUT` /
#' datainfo / dataset column names and the `options$search_space` string before
#' calling the Pharmpy tool. Works around Pharmpy's MFL parser, which
#' unconditionally uppercases every identifier in a search_space and then fails
#' the case-sensitive lookup against datainfo (see
#' <https://github.com/pharmpy/pharmpy/issues/4576>). Set to `FALSE` to disable.
#'
#' @return fit object
#'
#' @examples
#' \dontrun{
#' # Run 200 bootstrap samples on a fitted model
#' bs <- call_pharmpy_tool(
#'   id      = "run1",
#'   model   = model,
#'   results = results,
#'   tool    = "bootstrap",
#'   options = list(samples = 200)
#' )
#'
#' # Inspect parameter estimates (one row per sample)
#' head(as.data.frame(bs$parameter_estimates))
#'
#' # Plot distributions and overlay original estimates
#' orig <- setNames(results$parameter_estimates$estimates,
#'                  results$parameter_estimates$parameter)
#' plot_bootstrap(bs, original_estimates = orig)
#' }
#'
#' @export
call_pharmpy_tool <- function(
  id,
  model = NULL,
  results = NULL,
  tool = NULL,
  folder = NULL,
  clean = TRUE,
  verbose = TRUE,
  force = FALSE,
  options = list(),
  remove_tables = TRUE,
  keep = NULL,
  uppercase_mfl = TRUE
) {

  if(is.null(tool)) {
    cli::cli_abort("Please provide Pharmpy `tool` to run.")
  }
  if(is.null(model) && is.null(results)) {
    cli::cli_abort("Please provide `model` and/or `results` to start Pharmpy tool.")
  }
  if(is.null(model)) {
    if(!is.null(attr(results, "model"))) {
      if(verbose)
        cli::cli_alert_info("No `model` provided, taking from `results` object")
      model <- attr(results, "model")
    } else {
      cli::cli_abort("Please provide `model` to start Pharmpy tool.")
    }
  }

  ## Resolved here rather than next to the run folder below: `keep` is checked
  ## against it before the base fit runs.
  if(is.null(folder)) {
    folder <- getwd()
  }

  ## `keep`: copy the record out of the run folder and remove it. Checked here,
  ## with the other arguments, so a bad `keep` errors before the base fit runs
  ## -- but only *armed* once the run folder is resolved, since the handler
  ## removes it. `keep_created` records whether the folder is this call's to
  ## remove; both candidate locations are checked because the run folder below
  ## prefers an existing `getwd()/id` over `folder/id`.
  keep_created <- FALSE
  if(!is.null(keep)) {
    validate_keep_folder(keep, staging = file.path(folder, id), base = folder)
    keep_created <- !dir.exists(file.path(getwd(), id)) &&
      !dir.exists(file.path(folder, id))
  }

  ## Pharmpy can drive nlmixr2 for modelsearch / covsearch / iivsearch /
  ## ruvsearch / amd / bootstrap (each candidate model is fit via
  ## pharmpy.tools.fit, which honours `esttool`). Upstream support is
  ## fairly young, so we surface a one-time info note pointing at the
  ## runtime requirements; the actual fitting is dispatched to pharmpy.
  ##
  ## Requirements when running these tools against an nlmixr-format model:
  ##   - Python package `pyreadr` installed (pharmpy reads nlmixr fit
  ##     results from .RData files).
  ##   - The system `Rscript` that pharmpy invokes must have a working
  ##     nlmixr2 install compatible with its data.table version.
  engine <- get_tool_from_model(model)
  search_tools <- c(
    "modelsearch", "covsearch", "iivsearch", "ruvsearch",
    "amd", "bootstrap"
  )
  req_results <- c("modelsearch", "covsearch", "iivsearch", "ruvsearch", "amd", "structsearch")
  ## Tools that only support NONMEM-format models: Pharmpy has no (or immature)
  ## nlmixr dispatch for these, so abort early for nlmixr-format models rather
  ## than letting them fail deep inside Pharmpy. This abort is what keeps the
  ## nlmixr code paths below (esttool injection, report suppression) from ever
  ## running for these tools; those paths are additionally gated on
  ## `engine != "nonmem"`. (Note `ruvsearch` is also listed in `search_tools`,
  ## but that membership is inert for it: it can only reach here with an
  ## nlmixr engine via the abort, so the `engine != "nonmem"` blocks never fire.)
  nonmem_only_tools <- c("ruvsearch", "structsearch")
  if(tool %in% nonmem_only_tools && engine != "nonmem") {
    cli::cli_abort(c(
      "Pharmpy {.val {tool}} does not currently support nlmixr-format models.",
      i = "Use a NONMEM-format model for {.val {tool}}."
    ))
  }

  ## `keep` is a record of what NONMEM ran (see `keep_pattern_pharmpy_tool`).
  ## An nlmixr-driven search writes its candidate fits as `.R` / `.RData`
  ## instead, which the pattern does not match, so keeping the record here
  ## would copy nothing out and then remove the run folder with the fits still
  ## in it. Dropped rather than honoured, the way `run_nlme(keep = )` is a
  ## no-op for nlmixr-format models.
  if(!is.null(keep) && engine != "nonmem") {
    cli::cli_warn(c(
      "Ignoring {.arg keep}: it only applies to NONMEM-format models.",
      i = "An nlmixr-format search writes no NONMEM record to keep."
    ))
    keep <- NULL
  }
  ## Pharmpy's nlmixr backend has bugs that make every candidate fit raise
  ## before its results can be read; patch them before dispatching.
  ## See `patch_pharmpy_nlmixr_results()` (#121). Best-effort: on a Pharmpy
  ## layout where the nlmixr backend cannot be imported (older
  ## `pharmpy.plugins.nlmixr`, missing optional dependency) this must not abort
  ## tools that never touch that backend.
  if(engine != "nonmem") {
    tryCatch(
      patch_pharmpy_nlmixr_results(),
      error = function(e) {
        if(verbose) {
          cli::cli_alert_warning(
            "Could not patch Pharmpy's nlmixr backend: {conditionMessage(e)}"
          )
          cli::cli_bullets(c(
            i = "Continuing unpatched; nlmixr candidate fits may fail to be read."
          ))
        }
      }
    )
  }
  needs_native_nlmixr_results <- tool %in% req_results && engine != "nonmem"
  if(tool %in% search_tools && engine != "nonmem") {
    if(verbose) {
      cli::cli_alert_info(
        "Running {.val {tool}} against an nlmixr-format model."
      )
      cli::cli_bullets(c(
        i = "Pharmpy will dispatch each candidate fit via {.code pharmpy.tools.fit(esttool = 'nlmixr')}; ensure {.pkg pyreadr} (Python) and a working {.pkg nlmixr2} install are available to the Rscript that pharmpy invokes."
      ))
    }
    options[["esttool"]] <- "nlmixr"
  }

  ## Remove $TABLE records, if requested
  if(remove_tables) {
    if(verbose) cli::cli_alert_info("Removing $TABLE records from model")
    model <- remove_tables_from_model(model)
  }
  # Ensure residuals are outputted, when needed for the tool
  if(tool == "ruvsearch") {
    if(remove_tables) {
      cli::cli_alert_warning("`remove_tables` is set to `TRUE`, but `ruvsearch` requires a table with residuals to function. Adding back $TABLE record with residuals and basic fit info.")
    }
    model <- model |>
      add_default_output_tables("fit")
  }
  ## Check results, if needed rerun model
  if(((is.null(results) && tool %in% req_results) || tool == "ruvsearch") &&
     !needs_native_nlmixr_results) {
    if(verbose)
      cli::cli_alert_info("No `results` provided, running the model first to generate `results` object.")
    results <- run_nlme(
      id = id,
      model = model,
      force = force
    )
  }

  ## For tools that require results, prefer the model stored in the results
  ## object. That model was re-read from the run folder by run_nlme() and
  ## therefore carries the correct file path needed for Pharmpy to resolve
  ## output tables (sdtab etc.) when running in a Dask worker.
  if(tool %in% req_results && !is.null(results)) {
    model_from_results <- attr(results, "model")
    if(!is.null(model_from_results)) {
      if(!is.null(model) && verbose) {
        cli::cli_alert_info("Using model stored in `results` to ensure file path consistency.")
      }
      model <- model_from_results
    }
  }

  ## TMDD structsearch: seed the target-binding parameters. Pharmpy's
  ## `create_qss_models()` derives sane initial estimates for POP_KDC (= POP_KM)
  ## and POP_KINT (= POP_KM * POP_CLMM / (R_0 * VC)) *only* when the base-fit
  ## results carry POP_KM and POP_CLMM. A plain linear PK base fit has neither,
  ## so every QSS candidate starts from POP_KINT = POP_KDC = 0.1 and the stiff
  ## TMDD ODE diverges (PRED EXIT), which cascades into a Pharmpy
  ## `KeyError('POP_KINT')`. Passing `kd` augments the results with POP_KM (= kd,
  ## the target dissociation constant, in concentration units) and POP_CLMM
  ## (= the fitted POP_CL) so the search starts from a physiologically-plausible
  ## point. Ignored for non-TMDD tools or when the base is already MM-parameterised.
  if(tool == "structsearch" && identical(options$type, "tmdd") &&
     !is.null(options$kd) && !is.null(results)) {
    results <- seed_tmdd_results(results, kd = options$kd, verbose = verbose)
  } else if(!is.null(options$kd)) {
    cli::cli_alert_warning(
      "Ignoring {.code kd}: it only applies to {.code tool = \"structsearch\"} with \\
       {.code options$type = \"tmdd\"} and non-NULL {.code results}. No seeding performed."
    )
  }
  options$kd <- NULL  # `kd` is a pharmr.extra convenience, not a run_structsearch arg

  ## Prepare run folder
  run_folder <- file.path(getwd(), id)
  if(!dir.exists(run_folder))
    run_folder <- create_run_folder(id, folder, force, verbose)

  ## Arm `keep` (see the check up top): everything below this point runs the
  ## tool, so a search that aborts part-way still keeps what it managed to
  ## write, while an argument error above leaves the run folder alone. Checked
  ## again against the folder actually resolved; the subfolder-of-base check is
  ## already done, so only "keep is not inside the run folder" is re-run here.
  if(!is.null(keep)) {
    keep <- validate_keep_folder(keep, staging = run_folder)
    ## What the run folder held before the tool ran: a folder handed to a
    ## search already holds the base fit `run_nlme()` wrote into it, and a tool
    ## that falls over before writing anything must not have those files pass
    ## for a record of its own. They are still copied out once the tool has
    ## written something -- the base fit is part of a search's record.
    keep_before <- record_snapshot(run_folder, keep_pattern_pharmpy_tool)
    on.exit(
      keep_nonmem_record(
        run_folder, keep,
        created = keep_created, pattern = keep_pattern_pharmpy_tool,
        before = keep_before
      ),
      add = TRUE
    )
  }

  ## Clean Pharmpy run folders, if requested
  clean_pharmpy_runfolders(id, folder, tool, remove = clean)

  ## Run tool
  if(verbose) {
    cli::cli_alert_info(
      paste0("Starting {tool} in ", run_folder)
    )
  }

  ## - simulation: ensure it is a simulation
  if(tool == "simulation") {
    if(verbose)
      cli::cli_alert_info("Making sure model is a simulation model")
    model <- model |>
      pharmr::set_simulation(n = PKPDsim::ifelse0(options$n, 1)) |>
      pharmr::set_name("sim")
    options$n <- NULL
  }

  ## Pharmpy 2.0's run_iivsearch fails on search_space = NULL, so supply one.
  ## `IIV?` makes each term optional and the search tries every subset;
  ## `IIV(@PK,EXP)` makes them all mandatory, which is one model and no search.
  if(tool == "iivsearch" && is.null(options$search_space)) {
    options$search_space <- "IIV?(@PK,EXP)"
    if(verbose)
      cli::cli_alert_info(
        "No `search_space` provided; defaulting to {.val IIV?(@PK,EXP)}, which tries IIV on every subset of the PK parameters."
      )
  }

  ## MFL case-sensitivity workaround (pharmpy/pharmpy#4576): the MFL parser
  ## uppercases all identifiers in `search_space`, then validates them
  ## case-sensitively against `datainfo.names`. To make lowercase column
  ## conventions work, warn on lowercase identifiers in the search_space and
  ## uppercase both the search_space string and the model's columns. Only
  ## applied when an MFL `search_space` is actually being passed, to avoid
  ## mutating column names for tools that don't consume MFL (bootstrap,
  ## simulation, etc.).
  if(uppercase_mfl && !is.null(options$search_space)) {
    lowercase_ids <- detect_lowercase_identifiers(options$search_space)
    if(length(lowercase_ids) > 0 && verbose) {
      cli::cli_alert_warning(
        "{.code search_space} contains lowercase identifier{?s}: {.val {lowercase_ids}}."
      )
      cli::cli_bullets(c(
        i = "Pharmpy's MFL parser uppercases all identifiers (see {.url https://github.com/pharmpy/pharmpy/issues/4576}); uppercasing now."
      ))
    }
    options$search_space <- toupper(options$search_space)
    renamed <- uppercase_model_columns(model)
    if(length(renamed$renamed) > 0) {
      if(verbose) {
        cli::cli_alert_info(
          "Uppercased {length(renamed$renamed)} model column{?s} to match MFL parser: {.val {paste0(names(renamed$renamed), ' -> ', unname(renamed$renamed))}}"
        )
      }
      model <- renamed$model
    }
  }

  if(needs_native_nlmixr_results &&
     !inherits(results, "pharmpy.workflows.results.ModelfitResults")) {
    if(verbose) {
      cli::cli_alert_info(
        "Converting nlmixr modelfit results to Pharmpy-native results for {.val {tool}}."
      )
      cli::cli_bullets(c(
        i = "This avoids refitting the input model before running the Pharmpy search tool."
      ))
    }
    native_results <- tryCatch(
      as_native_pharmpy_modelfit_results(results),
      error = function(e) {
        attr(e, "pharmr_extra_native_conversion_failed") <- TRUE
        e
      }
    )
    if(inherits(native_results, "error")) {
      if(verbose) {
        cli::cli_alert_warning(
          "Could not convert nlmixr results to Pharmpy-native results; refitting input model."
        )
        cli::cli_bullets(c(
          i = conditionMessage(native_results)
        ))
      }
      native_results <- NULL
    }
    if(!is.null(native_results)) {
      results <- native_results
    } else {
      if(verbose) {
        cli::cli_alert_info(
          "Generating Pharmpy-native nlmixr modelfit results for {.val {tool}}."
        )
        cli::cli_bullets(c(
          i = "The R-shaped {.fn run_nlme} result cannot be passed to Pharmpy search tools directly."
        ))
      }
      results <- withr::with_dir(run_folder, {
        pharmr::fit(model, esttool = "nlmixr", name = "input", ncores = 1)
      })
    }
  }

  ## Tools inside a job count the host's cores, so cap concurrent fits at the task's allotment.
  options$ncores <- cap_ncores(options$ncores, dispatcher = options$dispatcher, verbose = verbose)

  ## prepare arguments for call
  args <- c(
    list(model = model),
    options
  )
  if(tool %in% req_results) {
    args$results <- results
  }

  ## temporary rename of resamples argument
  ## TODO: remove after move to Pharmpy 2.0
  if(tool == "bootstrap") { 
    v_pharmpy <- stringr::str_split(as.character(packageVersion("pharmr")), "\\.")[[1]] |> 
      as.numeric()
    if(v_pharmpy[1] < 2) {
      if(!is.null(args$samples)) {
        args$resamples <- args$samples
        args$samples <- NULL
      }
    }
  }
  
  ## make the call to the Pharmpy tool
  restore_report_available <- NULL
  if(tool %in% search_tools && engine != "nonmem") {
    restore_report_available <- suppress_pharmpy_reports()
    on.exit(restore_report_available(), add = TRUE)
  }

  tryCatch({
    withr::with_dir(run_folder, {
      res <- do.call(
        paste0("run_", tool),
        envir = asNamespace("pharmr"),
        args = args
      )
    })
  }, error = function(e) {
    cli::cli_abort("Pharmpy error running {tool}: {e}")
  })
  if(is.null(res)) {
    cli::cli_abort("Pharmpy error running {tool}.")
  }

  ## Post-processing, tool-specific
  ## Save final model to file, and attach to output object
  if(stringr::str_detect(tool, "(.*search|amd)")) {
    ## A degenerate candidate fit can return an estimate outside its
    ## parameter's bounds (nlmixr2 reports the unconstrained optimum, e.g. a
    ## negative POP_CL for a structurally wrong candidate), which Pharmpy
    ## rejects when it is written back as an initial estimate. That should not
    ## throw away a search that otherwise completed, so fall back to the final
    ## model with its original inits.
    ## A search can complete without producing a final model at all; in that
    ## case there is nothing to update or write, and `update_parameters(NULL)`
    ## would only turn that into a confusing `writeLines(NULL)` error.
    if(is.null(res$final_model)) {
      if(verbose) {
        cli::cli_alert_warning("{.val {tool}} returned no final model; nothing written.")
      }
      final_model <- NULL
    } else {
      final_model <- tryCatch(
        update_parameters(res$final_model, res$final_results),
        error = function(e) {
          cli::cli_alert_warning(
            "Could not update the final model with its estimates: {conditionMessage(e)}"
          )
          cli::cli_bullets(c(
            i = "Returning the final model with its original initial estimates."
          ))
          res$final_model
        }
      )
    }
    if(!is.null(final_model)) {
      writeLines(
        final_model$code,
        file.path(run_folder, glue::glue("final_{tool}.mod"))
      )
      attr(res, "final_model") <- final_model
    }
  }
  if(tool == "simulation") {
    pharmpy_runfolders <- get_pharmpy_runfolders(
      id = id,
      folder = folder,
      tool = tool
    )
    full_table_path <- file.path(run_folder, utils::tail(pharmpy_runfolders, 1), "models", "sim")
    tables <- get_tables_from_fit(
      model,
      path = full_table_path
    )
    if(verbose) {
      if(length(tables) > 0) {
        cli::cli_alert_info(paste0("Attaching {length(tables)} table", ifelse(length(tables) > 1, "s", ""), " from {tool} to output"))
      } else {
        cli::cli_alert_info("No tables found from {tool} at {full_run_path}")
      }
      attr(res, "tables") <- tables
    }
  }

  res

}

suppress_pharmpy_reports <- function() {
  reticulate::py_run_string("
import pharmpy.tools.reporting as _pharmr_extra_reporting
if not hasattr(_pharmr_extra_reporting, '_pharmr_extra_report_available'):
    _pharmr_extra_reporting._pharmr_extra_report_available = _pharmr_extra_reporting.report_available
_pharmr_extra_reporting.report_available = lambda results: False
")
  function() {
    reticulate::py_run_string("
import pharmpy.tools.reporting as _pharmr_extra_reporting
if hasattr(_pharmr_extra_reporting, '_pharmr_extra_report_available'):
    _pharmr_extra_reporting.report_available = _pharmr_extra_reporting._pharmr_extra_report_available
    delattr(_pharmr_extra_reporting, '_pharmr_extra_report_available')
")
  }
}

#' Seed TMDD target-binding parameters into a base-fit results object
#'
#' Returns a copy of `results` whose `parameter_estimates` gains `POP_KM` (= `kd`)
#' and `POP_CLMM` (= the fitted `POP_CL`). Pharmpy's TMDD `structsearch` uses these
#' to seed the QSS candidates' `POP_KDC` / `POP_KINT`; without them the stiff TMDD
#' ODE diverges. Used internally by [call_pharmpy_tool()] when `tool = "structsearch"`,
#' `options$type = "tmdd"` and `options$kd` is supplied. If the results already carry
#' `POP_KM`/`POP_CLMM` (an MM-parameterised base) the object is returned unchanged.
#'
#' @param results a Pharmpy `ModelfitResults` object (e.g. from [run_nlme()]).
#' @param kd target dissociation constant seed (concentration units).
#' @param verbose emit an info message?
#'
#' @return a `ModelfitResults` with augmented `parameter_estimates`.
#' @keywords internal
seed_tmdd_results <- function(results, kd, verbose = TRUE) {
  pe <- results$parameter_estimates
  nm <- names(pe)
  ## For NONMEM `ModelfitResults`, `parameter_estimates` may be an unconverted
  ## pandas Series (names() == NULL); convert so we can index it by name. See
  ## the same fallback in run_sim.R.
  if(is.null(nm) && inherits(pe, "python.builtin.object")) {
    pe <- reticulate::py_to_r(pe)
    nm <- names(pe)
  }
  if(all(c("POP_KM", "POP_CLMM") %in% nm)) {
    return(results)
  }
  if(!"POP_CL" %in% nm) {
    cli::cli_alert_warning(
      "Cannot seed TMDD parameters: base results have no {.val POP_CL}. Proceeding without seeding."
    )
    return(results)
  }
  ## Only add the parameters that are missing, so a partial-MM base fit keeps
  ## its already-fitted POP_KM / POP_CLMM instead of having them overwritten by
  ## the raw seed (a duplicate index would silently clobber the fitted value).
  new_vals <- stats::setNames(as.numeric(pe), nm)
  if(!"POP_KM" %in% nm) {
    new_vals <- c(new_vals, POP_KM = as.numeric(kd))
  }
  if(!"POP_CLMM" %in% nm) {
    new_vals <- c(new_vals, POP_CLMM = as.numeric(pe[["POP_CL"]]))
  }
  pd <- reticulate::import("pandas", convert = FALSE)
  dc <- reticulate::import("dataclasses", convert = FALSE)
  ser <- pd$Series(as.list(new_vals))
  if(verbose) {
    cli::cli_alert_info(
      "Seeding TMDD target parameters for structsearch ({.code POP_KM = {kd}}, {.code POP_CLMM = POP_CL})."
    )
  }
  dc$replace(results, parameter_estimates = ser)
}

#' Cap Pharmpy's concurrent model fits at the job's CPU allotment
#'
#' Pharmpy runs one model fit per core it counts, and inside a container it counts the host's
#' cores, not the task's. When the job platform states the task's vCPU in `COMPUTE_TASK_VCPU`,
#' `ncores` is capped at it: an unset `ncores` becomes the allotment (1 under the `local_serial`
#' dispatcher, so a serial run is not turned into an MPI run), and a larger one is lowered. Without
#' `COMPUTE_TASK_VCPU`, `ncores` is returned as given.
#'
#' @param ncores the `ncores` requested, or `NULL`.
#' @param allotment the task's vCPU, as text. Defaults to `COMPUTE_TASK_VCPU`.
#' @param dispatcher the Pharmpy dispatcher requested, or `NULL` for Pharmpy's default.
#' @param verbose print the cap that applies?
#' @returns the `ncores` to pass to Pharmpy: an integer, or `NULL` when nothing caps it.
#' @keywords internal
cap_ncores <- function(ncores = NULL, allotment = Sys.getenv("COMPUTE_TASK_VCPU"), dispatcher = NULL,
                       verbose = TRUE) {
  if(!is.null(ncores) && !(is.numeric(ncores) && length(ncores) == 1 && !is.na(ncores) &&
                           ncores >= 1 && ncores == floor(ncores))) {
    cli::cli_abort("{.arg ncores} must be a positive whole number, got {.val {ncores}}.")
  }
  if(!nzchar(allotment)) {
    return(ncores)
  }
  if(!grepl("^[1-9][0-9]*$", allotment)) {
    cli::cli_abort("{.envvar COMPUTE_TASK_VCPU} must be a positive whole number, got {.val {allotment}}.")
  }
  limit <- as.integer(allotment)
  n <- if(!is.null(ncores)) min(as.integer(ncores), limit)
       else if(identical(dispatcher, "local_serial")) 1L
       else limit
  if(verbose) {
    cli::cli_alert_info("Using {.arg ncores} = {n} (this job has {limit} vCPU).")
  }
  n
}

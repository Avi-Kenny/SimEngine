#' Run the simulation
#'
#' @description This is the workhorse function of \pkg{SimEngine} that actually
#'     runs the simulation. This should be called after all functions that set
#'     up the simulation (\code{set_config}, \code{set_script}, etc.) have been
#'     called.
#' @param sim A simulation object of class \code{sim_obj}, usually created by
#'     \code{\link{new_sim}}
#' @return The original simulation object but with the results attached (along
#'     with any errors and warnings). Results are stored in \code{sim$results},
#'     errors are stored in \code{sim$errors}, and warnings are stored in
#'     \code{sim$warnings}.
#' @examples
#' sim <- new_sim()
#' create_data <- function(n) { rpois(n, lambda=5) }
#' est_mean <- function(dat, type) {
#'   if (type=="M") { return(mean(dat)) }
#'   if (type=="V") { return(var(dat)) }
#' }
#' sim %<>% set_levels(n=c(10,100,1000), est=c("M","V"))
#' sim %<>% set_config(num_sim=1)
#' sim %<>% set_script(function() {
#'   dat <- create_data(L$n)
#'   lambda_hat <- est_mean(dat=dat, type=L$est)
#'   return (list("lambda_hat"=lambda_hat))
#' })
#' sim %<>% run()
#' sim$results %>% print()
#' @export
run <- function(sim) {
  UseMethod("run")
}

#' @export
run.sim_obj <- function(sim) {

  if (sim$vars$run_state!="pre run" && !sim$internals$update_sim) {
    stop(paste0("This simulation has already been run; use update_sim() to add",
                " or remove replicates"))
  }

  sim$vars$start_time <- Sys.time()

  # Refresh the objects visible from the environment the new_sim() call was
  #     executed within, so that objects created or changed after set_script()
  #     was called are available to the simulation script (in particular, this
  #     is needed when running in parallel; see add_calling_objects)
  add_calling_objects(sim)

  # Set the global reference to the environment of this simulation, which is
  #     used by batch() and use_method(). This was set by new_sim(), but may
  #     not be correct if the simulation object was loaded from a file or if
  #     another simulation object has since been created.
  ..e <- .GlobalEnv
  assign(x="..env", value=sim$vars$env, envir=..e)

  # Load packages; these were loaded by set_config(), but may not be if the
  #     simulation object was loaded from a file
  for (pkg in sim$config$packages) { do.call("library", list(pkg)) }

  # # This allows for update_on_cluster() to be run locally
  # if (sim$config$parallel=="cluster" && !running_on_ccs()) {
  #   sim$config$parallel <- "none"
  # }

  # Set up parallelization code
  if (running_on_ccs()) {

    if (is.na(sim$config$n_cores)) {
      sim$config$n_cores <- sim$vars$num_sim_total
      assign(x="..flag_batch_n_cores", value=T, envir=sim$vars$env)
    }

  } else if (sim$config$parallel) {

    # Create cluster, make the worker sessions resemble this one, and export
    #     everything in env
    ..cl <- parallel::makeCluster(sim$config$n_cores)
    on.exit(parallel::stopCluster(..cl), add=TRUE)
    setup_workers(..cl, required=c(sim$config$packages, "magrittr"))
    parallel::clusterExport(..cl, ls(sim$vars$env, all.names=T), sim$vars$env)
    parallel::clusterExport(..cl, "sim", environment())
    parallel::clusterExport(..cl, "..env", .GlobalEnv)

    # Register S4 classes and methods that were exported
    parallel::clusterCall(..cl, methods::cacheMetaData, .GlobalEnv, TRUE)

  } else {

    sim$config$n_cores <- 1

  }

  # Run the replicates assigned to core_id. If `pos` is supplied, only the
  #     replicates at those positions (within this core's ordered list of
  #     replicates) are run; this allows the replicates of a core to be run in
  #     chunks so that the progress bar can be updated between chunks. If `tick`
  #     is supplied, it is called after each replicate finishes.
  run_script <- function(core_id, pos=NULL, tick=NULL) {

    # Get sim_uids corresponding to core_id
    .core_id <- core_id
    ind0 <- which(sim$internals$sim_uid_grid$core_id==.core_id &
                  sim$internals$sim_uid_grid$to_run==T)
    sim_uids_to_run <- sim$internals$sim_uid_grid$sim_uid[ind0]

    # Group replicates so that all replicates in a batch run consecutively
    #     (batches are ordered by first appearance, so the order is unchanged if
    #     there are no shared batches). This allows objects created by batch()
    #     to be freed from the batch cache as soon as the batch is finished,
    #     rather than retaining them until the end of run().
    batch_ids_to_run <- sim$internals$sim_uid_grid$batch_id[ind0]
    ord <- order(match(batch_ids_to_run, batch_ids_to_run))
    sim_uids_to_run <- sim_uids_to_run[ord]
    batch_ids_to_run <- batch_ids_to_run[ord]

    # Flag (indexed by row of sim_uid_grid) the last replicate of each batch
    is_last_in_batch <- rep(FALSE, nrow(sim$internals$sim_uid_grid))
    last_uids <- sim_uids_to_run[
      c(batch_ids_to_run[-1]!=batch_ids_to_run[-length(batch_ids_to_run)], TRUE)
    ]
    is_last_in_batch[
      match(last_uids, sim$internals$sim_uid_grid$sim_uid)
    ] <- TRUE

    run_sim_uids <- function(i) {

      ..start_time <- Sys.time()

      # Set up references to levels row (L)
      ind1 <- ..uid_to_row[i]
      .level_id <- sim$internals$sim_uid_grid$level_id[ind1]
      ind2 <- which(sim$levels_grid$level_id==.level_id)
      L <- as.list(sim$levels_grid[ind2,])
      L$batch_id <- sim$internals$sim_uid_grid$batch_id[ind1]
      rm(.level_id)
      levs <- names(sim$levels)
      for (j in 1:length(levs)) {
        # Handle list-type levels
        if (sim$internals$levels_types[j]) {
          L[[levs[j]]] <- sim$levels[[levs[j]]][[L[[levs[j]]]]]
        }
      }
      for (obj_name in ls(sim$vars$env, all.names=T)) {
        obj <- get(obj_name, envir=sim$vars$env, inherits=FALSE)
        if (methods::is(obj,"function") && !is.null(environment(obj))) {
          assign(x="L", value=L, envir=environment(obj))
        }
      }
      assign(x="L", value=L, envir=sim$vars$env)
      rm(levs, L)

      # Set the seed
      set.seed(..seeds[i])

      # Actually run the run
      # Use withCallingHandlers to catch warnings and tryCatch to catch errors
      .gotWarnings <- character(0) # holds the warnings
      .catch_errors_and_warnings <- as.logical(
        sim$config$stop_at_error==FALSE || running_on_ccs()
      )
      if (.catch_errors_and_warnings) {
        withCallingHandlers(
          expr = {
            script_results <- tryCatch(
              expr = do.call(what="..script", args=list(), envir=sim$vars$env),
              error = function(e) { return(e) }
            )
          },
          warning = function(w) {
            .gotWarnings <<- c(.gotWarnings, conditionMessage(w))
            invokeRestart("muffleWarning")
          }
        )
      } else {
        script_results <- do.call(what="..script", args=list(),
                                  envir=sim$vars$env)
      }

      # The value of .complex must be a list; otherwise, treat this as an error
      #     in this replicate (rather than causing run() to fail after all
      #     replicates have finished)
      if (is.list(script_results) && !methods::is(script_results, "error") &&
          !is.null(script_results$.complex) &&
          !is.list(script_results$.complex)) {
        ..msg <- "The value of `.complex` must be a list."
        if (.catch_errors_and_warnings) {
          script_results <- simpleError(..msg)
        } else {
          stop(..msg, call.=FALSE)
        }
      }

      runtime <- as.numeric(difftime(Sys.time(), ..start_time), units="secs")

      # If this was the last replicate in its batch, free the objects that were
      #     cached by batch() (this uses the same lookup as batch())
      if (is_last_in_batch[ind1]) {
        ..env_batch <- get0("..env", envir=.GlobalEnv)
        if (is.environment(..env_batch)) {
          ..cache <- get0("..batch_cache", envir=..env_batch, inherits=FALSE)
          ..key <- as.character(sim$internals$sim_uid_grid$batch_id[ind1])
          if (is.environment(..cache) &&
              exists(..key, envir=..cache, inherits=FALSE)) {
            rm(list=..key, envir=..cache)
          }
        }
      }

      return(list(
        "sim_uid" = i,
        "runtime" = runtime,
        "results" = script_results,
        "warnings" = .gotWarnings
      ))

    }

    if (!is.null(pos)) { sim_uids_to_run <- sim_uids_to_run[pos] }

    ..uid_to_row <- integer(max(sim$internals$sim_uid_grid$sim_uid))
    ..uid_to_row[sim$internals$sim_uid_grid$sim_uid] <-
      seq_len(nrow(sim$internals$sim_uid_grid))

    if (length(sim_uids_to_run)>0) {
      set.seed(sim$config$seed)
      ..seeds <- as.integer(1e9*runif(max(sim_uids_to_run)))
    }

    res <- lapply(sim_uids_to_run, function(i) {
      r <- run_sim_uids(i)
      if (!is.null(tick)) { tick() }
      return(r)
    })

    return(res)

  }

  # Set core_ids based on whether sims are running on cluster
  if (running_on_ccs()) {
    core_ids <- sim$internals$tid
    if (core_ids>sim$config$n_cores) {
      stop(paste0("This simulation has n_cores=", sim$config$n_cores,
                     ", so this core will not be used."))
    }
    if (!sim$internals$update_sim) {
      num_batches <- max(sim$internals$sim_uid_grid$batch_id)
      if (core_ids>num_batches) {
        stop(paste0("This simulation only contains ", num_batches,
                       " replicate batches, so this core will not be used."))
      }
    }
  } else {
    core_ids <- c(1:max(sim$internals$sim_uid_grid$core_id))
  }

  # Number of replicates to run on each core
  n_per_core <- sapply(core_ids, function(c) {
    sum(sim$internals$sim_uid_grid$core_id==c &
        sim$internals$sim_uid_grid$to_run==T)
  })

  # Run simulations
  if (sim$config$parallel && !running_on_ccs()) {

    # Run in parallel. Output printed by the workers is not displayed, so the
    #     progress bar is drawn here by the main process. To allow this, the
    #     replicates assigned to each core are run in a series of rounds, with
    #     the progress bar updated after each round. Each core_id is always sent
    #     to the same worker (so that objects cached by batch() are available).
    ..run_script <- run_script
    parallel::clusterExport(..cl, "..run_script", environment())
    ..run_chunk <- function(core_id, pos) {
      get("..run_script", envir=.GlobalEnv)(core_id, pos)
    }
    environment(..run_chunk) <- .GlobalEnv
    # At the end of each round, all workers wait for the slowest one, which
    #     wastes time when replicate runtimes vary. To keep this cost small,
    #     each round contains at least ~25 replicates per core, and there are at
    #     most 20 rounds (i.e., the progress bar advances in steps of >=5%).
    n_rounds <- ifelse(sim$config$progress_bar,
                       max(1, min(floor(max(n_per_core)/25), 20)), 1)
    chunk_pos <- function(n, r) {
      b <- floor(n*(r-1)/n_rounds)
      e <- floor(n*r/n_rounds)
      if (e>b) { return(c((b+1):e)) } else { return(integer(0)) }
    }
    pb <- new_progress_bar(sum(n_per_core), sim$config$progress_bar)
    results_lists <- rep(list(list()), length(core_ids))
    for (r in seq_len(n_rounds)) {
      pos_list <- lapply(n_per_core, chunk_pos, r=r)
      res_r <- parallel::clusterMap(cl=..cl, fun=..run_chunk, core_ids,
                                    pos_list, SIMPLIFY=FALSE)
      for (j in seq_along(core_ids)) {
        results_lists[[j]] <- c(results_lists[[j]], res_r[[j]])
      }
      pb$tick(sum(sapply(res_r, length)))
    }
    pb$close()

  } else {

    # Run serially
    pb <- new_progress_bar(sum(n_per_core), sim$config$progress_bar)
    results_lists <- lapply(core_ids, run_script, tick=function() pb$tick(1))
    pb$close()

  }

  # Combine lists
  results_lists <- unlist(results_lists, recursive=F)

  # Error handling
  r_names <- names(results_lists[[1]]$results)
  if (any(r_names %in% disallowed_names())) {
    index <- min(which(r_names %in% disallowed_names()))
    stop(paste0("Your simulation script cannot return a key-value pair with th",
                "e key `", r_names[index], "`."))
  }


  # Separate errors from results
  results_lists_ok <- list()
  results_lists_warn <- list()
  results_lists_err <- list()
  for (i in 1:length(results_lists)) {
    if (methods::is(results_lists[[i]]$results, "error")) {
      results_lists_err[[length(results_lists_err)+1]] <- results_lists[[i]]
    } else {
      results_lists_ok[[length(results_lists_ok)+1]] <- results_lists[[i]]
    }
    if (length(results_lists[[i]]$warnings) > 0) {
      results_lists_warn[[length(results_lists_warn)+1]] <- results_lists[[i]]
    }
  }

  # Generate completion message
  num_ok <- length(results_lists_ok)
  num_err <- length(results_lists_err)
  num_warn <- length(results_lists_warn)

  # Helper function to add level variables to results/errors/warnings dataframes
  add_level_vars <- function(df, return_batch_id, complex=F) {

    # Add level_id (and possibly batch_id)
    sim_uid_grid_vars <- c("sim_uid", "level_id", "rep_id")
    if (return_batch_id) { sim_uid_grid_vars[4] <- "batch_id" }

    if (complex) {

      rows <- match(sapply(df, function(x) x$sim_uid),
                    sim$internals$sim_uid_grid$sim_uid)
      df <- Map(function(x, row) {
        vars <- as.list(sim$internals$sim_uid_grid[row,sim_uid_grid_vars[-1]])
        row2 <- which(sim$levels_grid$level_id==vars$level_id)
        level_vars <- as.list(sim$levels_grid[row2,])[-1]
        return(c(x, vars, level_vars))
      }, df, rows)

    } else {

      df <- dplyr::inner_join(
        df,
        sim$internals$sim_uid_grid[,sim_uid_grid_vars],
        by = "sim_uid"
      )

      # Add level variables
      df <- dplyr::inner_join(df, sim$levels_grid, by="level_id")

      # Reorder columns and sort result
      df %<>% dplyr::relocate(
        c(sim_uid_grid_vars[sim_uid_grid_vars!="sim_uid"],
          sim$internals$level_names),
        .after = "sim_uid"
      )
      df %<>% dplyr::arrange(.data$level_id, .data$rep_id)

    }

    return(df)

  }

  # Convert results to data frame and pull out complex data
  if (num_ok>0) {

    # Handle standard results
    results_lists_ok2 <- lapply(results_lists_ok, function(r) {
      r$results$.complex <- NULL
      if (length(r$results)>0) {
        c("sim_uid"=r$sim_uid, "runtime"=r$runtime, r$results)
      } else {
        list("sim_uid"=r$sim_uid, "runtime"=r$runtime)
      }
    })
    results_df <- data.table::rbindlist(results_lists_ok2)

    # Change invalid columns names
    ..rdf_names <- names(results_df)
    ..rdf_names_valid <- make.names(..rdf_names, unique=TRUE)

    if (!identical(..rdf_names,..rdf_names_valid)) {
      names(results_df) <- ..rdf_names_valid
      warning("Some invalid column names were changed.", call.=FALSE)
    }

    # Handle complex results (from all replicates that returned complex data,
    #     not only the first replicate)
    has_complex <- vapply(results_lists_ok, function(r) {
      !is.null(r$results$.complex)
    }, logical(1))
    if (any(has_complex)) {
      rl_complex <- results_lists_ok[has_complex]
      names(rl_complex) <- paste0("sim_uid_",
                                  sapply(rl_complex, function(r) r$sim_uid))
      sim$results_complex <- lapply(rl_complex, function(r) {
        c(sim_uid=r$sim_uid, r$results$.complex)
      })
      sim$results_complex <- add_level_vars(sim$results_complex,
                                            sim$config$return_batch_id,
                                            complex=T)
    }

    # Add levels variables and attach to sim
    results_df <- add_level_vars(results_df, sim$config$return_batch_id)
    sim$results <- as.data.frame(results_df)

  }

  # Convert errors to data frame
  if (num_err>0) {

    results_lists_err <- lapply(results_lists_err, function(r) {
      list("sim_uid" = r$sim_uid,
           "runtime" = r$runtime,
           "message" = r$results$message,
           "call" = ifelse(is.null(r$results$call), NA,
                           paste(deparse(r$results$call), collapse="")))
    })
    errors_df <- data.table::rbindlist(results_lists_err)

    # Add levels variables and attach to sim
    errors_df <- add_level_vars(errors_df, sim$config$return_batch_id)
    sim$errors <- as.data.frame(errors_df)

  }

  # Convert warnings to data frame
  if (num_warn>0) {

    results_lists_warn <- lapply(results_lists_warn, function(r) {
      list("sim_uid" = r$sim_uid,
           "runtime" = r$runtime,
           "message" = paste(r$warnings, collapse="; "))
    })
    warnings_df <- data.table::rbindlist(results_lists_warn)

    # Add levels variables and attach to sim
    warnings_df <- add_level_vars(warnings_df, sim$config$return_batch_id)
    sim$warnings <- as.data.frame(warnings_df)

  }

  # Sort output, since the order in which replicates finish varies by mode
  sim <- sort_output(sim)

  # Set states
  if (num_warn==0) { sim$warnings <- "No warnings" }
  if (num_ok>0 && num_err==0) {
    sim$errors <- "No errors"
  } else if (num_err>0 && num_ok==0) {
    sim$results <- "Errors detected in 100% of simulation replicates"
  } else if (num_ok==0 && num_err==0) {
    stop("An unknown error occurred (CODE 101)")
  }

  # Update variables
  sim$vars$run_state <- update_run_state(sim)
  sim$vars$end_time <- Sys.time()
  sim$vars$total_runtime <- as.numeric(
    difftime(sim$vars$end_time, sim$vars$start_time),
    units = "secs"
  )
  sim$internals$sim_uid_grid$to_run <- F

  # Remove global L if it was created
  suppressWarnings( rm("L", envir=.GlobalEnv) )

  # Clear the batch_cache
  assign(x="..batch_cache", value=new.env(), envir=sim$vars$env)
  assign(x="batch_levels", value=sim$config$batch_levels,
         envir=get(x="..batch_cache", envir=sim$vars$env))

  # Display completion message
  pct_err <- round((100*num_err)/(num_err+num_ok),0)
  pct_warn <- round((100*num_warn)/(num_err + num_ok),0)
  if (pct_err==0 & pct_warn == 0) {
    message("Done. No errors or warnings detected.\n")
  } else if (pct_err > 0) {
    message(paste0("Done. Errors detected in ", pct_err,
                   "% of simulation replicates. Warnings detected in ",
                   pct_warn, "% of simulation replicates.\n"))
  } else {
    message(paste0("Done. No errors detected. Warnings detected in ", pct_warn,
                   "% of simulation replicates.\n"))
  }

  return (sim)

}

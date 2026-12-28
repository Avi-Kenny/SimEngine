# This section contains functions that are either intentionally not documented
#   or that are not exported



#' Print method for class \code{sim_obj}
#' @noRd
#' @export
print.sim_obj <- function(x, ...) {
  sim <- x
  cat("SimEngine: simulation object (class \"sim_obj\")\n")
  cat("----------------------------------------------\n")
  cat("Configuration: \n")
  for (i in 1:length(sim$config)) {
    cat(paste0("    ",names(sim$config)[i],": ",sim$config[i],"\n"))
  }
  if (length(sim$levels)>0) {
    cat("Levels: \n")
    for (i in 1:length(sim$levels)) {
      cat(paste0("    ",names(sim$levels)[i],": ",sim$levels[i],"\n"))
    }
  }
  if (length(sim$scripts)>0) {
    cat("Scripts: \n")
    for (i in 1:length(sim$scripts)) {
      cat(paste0("    ",names(sim$scripts)[i],"\n"))
    }
  }
  cat(paste0("State: ",sim$vars$run_state,"\n"))
}



#' Create a text progress bar
#'
#' @param n_total Total number of replicates that will be run
#' @param show Boolean; if FALSE, a no-op progress bar is returned
#' @return A list with two functions: \code{tick(n)}, which advances the
#'     progress bar by \code{n} replicates, and \code{close()}, which closes it
#' @noRd
new_progress_bar <- function(n_total, show=TRUE) {
  if (!show || n_total<1) {
    return(list(tick=function(n=1) {}, close=function() {}))
  }
  pb <- utils::txtProgressBar(min=0, max=n_total, style=3, char="#", width=40)
  n_done <- 0
  list(
    tick = function(n=1) {
      n_done <<- min(n_done+n, n_total)
      utils::setTxtProgressBar(pb, n_done)
    },
    close = function() { close(pb) }
  )
}



#' Function for internal error handling
#'
#' @param obj The object to check for errors (can be a list)
#' @param err The type of error to check for (character string)
#' @param name Name of the object; if not provided, the name of the obj variable
#'     is used
#' @param other A generic argument that can be used to pass in additional info
#' @param msg A custom error message
#' @return Throws and error or returns NULL
#' @noRd
handle_errors <- function(obj, err, name=NA, other=NA, msg=NA) {

  if (is.na(name)) { name <- deparse(substitute(obj)) }

  # Throw error (without function call) if obj is not found
  tryCatch(.e <- obj, error = function(e) {
    msg <- e$message
    stop(msg, call.=FALSE)
  })

  switch(err,

    "is.boolean" = {
      if (!(is.logical(obj) && length(obj) == 1)) {
        if (is.na(msg)) {
          msg <- paste0("`",name,"` must be of type 'logical', of length 1")
        }
        stop(msg, call.=FALSE)
      }
    },

    "is.numeric" = {
      if (!(is.numeric(obj) && length(obj) == 1)) {
        if (is.na(msg)) {
          msg <- paste0("`",name,"` must be numeric, of length 1")
        }
        stop(msg, call.=FALSE)
      }
    },

    "is.numeric.vec" = {
      if (!(is.numeric(obj))) {
        if (is.na(msg)) {
          msg <- paste0("`",name,"` must be numeric")
        }
        stop(msg, call.=FALSE)
      }
    },

    "is.in" = {
      if (length(obj)>1) {
        stop(paste0("`",name,"` cannot be a vector"), call.=FALSE)
      } else if (!(obj %in% other)) {
        if (is.na(msg)) {
          msg <- paste0("'",obj,"' is not a valid option for `",name,"`")
        }
        stop(msg, call.=FALSE)
      }
    },

    "is.function" = {
      if (!is.function(obj)) {
        if (is.na(msg)) {
          msg <- paste0("`",name,"` must be a function")
        }
        stop(msg, call.=FALSE)
      }
    },

    "is.character" = {
      if (!(is.character(obj) && length(obj)==1)) {
        if (is.na(msg)) {
          msg <- paste0("`",name,"` must be a character string, of length 1")
        }
        stop(msg, call.=FALSE)
      }
    },

    "is.character.vec" = {
      if (!(is.character(obj))) {
        if (is.na(msg)) {
          msg <- paste0("`",name,"` must be a character vector")
        }
        stop(msg, call.=FALSE)
      }
    },

    "is.null" = {
      if (is.null(obj)) {
        if (is.na(msg)) {
          msg <- paste0("`",name,"` must not be NULL")
        }
        stop(msg, call.=FALSE)
      }
    },

    "is.na" = {
      if (!is.null(obj) && is.na(obj)) {
        if (is.na(msg)) {
          msg <- paste0("`",name,"` must not be NA")
        }
        stop(msg, call.=FALSE)
      }
    },

    "error type" = {}

  )
}



#' Function for creating or updating sim_uid_grid
#'
#' @param sim A simulation object of class \code{sim_obj}, usually created by
#'     \code{\link{new_sim}}
#' @return sim_uid_grid dataframe
#' @noRd
update_sim_uid_grid <- function(sim) {

  sim_uid_grid_new <- expand.grid(list(
    "level_id" = sim$levels_grid$level_id,
    "rep_id" = c(1:sim$config$num_sim)
  ))
  sim_uid_grid_new %<>% dplyr::arrange(.data$level_id, .data$rep_id)
  sim_uid_grid_new$active <- T

  if (attr(sim$internals$sim_uid_grid, "blank")) {

    sim_uid_grid <- cbind(
      sim_uid = c(1:nrow(sim_uid_grid_new)),
      sim_uid_grid_new
    )
    sim_uid_grid$to_run <- T

  } else {

    # Mark removed sim_uids as active=F
    sim_uid_grid <- sim$internals$sim_uid_grid
    was_inactive <- !sim_uid_grid$active
    sim_uid_grid <- dplyr::left_join(
      sim_uid_grid[,-which(names(sim_uid_grid)=="active")],
      sim_uid_grid_new,
      by = c("level_id", "rep_id")
    )
    inds <- which(is.na(sim_uid_grid$active))
    sim_uid_grid$active[inds] <- F
    sim_uid_grid$to_run[inds] <- F

    # Sim_uids that were previously removed and have now been added back must be
    #     run, unless their results/errors still exist (i.e., they were removed
    #     and added back without calling update_sim() in between)
    uids_done <- c(
      if (is.data.frame(sim$results)) { sim$results$sim_uid },
      if (is.data.frame(sim$errors)) { sim$errors$sim_uid }
    )
    sim_uid_grid$to_run[
      was_inactive & sim_uid_grid$active & !(sim_uid_grid$sim_uid %in% uids_done)
    ] <- T

    # Remove old batch_id and core_id columns
    sim_uid_grid$batch_id <- NULL
    sim_uid_grid$core_id <- NULL

    # Subset sim_uid_grid_new to new sim_uids
    sim_uid_grid_new <- dplyr::anti_join(
      sim_uid_grid_new,
      sim_uid_grid[,c("level_id", "rep_id")],
      by = c("level_id", "rep_id")
    )

    if (nrow(sim_uid_grid_new)>0) {

      sim_uid_grid_new$to_run <- T

      # Add new sim_uids to sim_uid_grid_new
      max_uid <- max(sim_uid_grid$sim_uid)
      sim_uid_grid_new <- cbind(
        sim_uid = max_uid + c(1:nrow(sim_uid_grid_new)),
        sim_uid_grid_new
      )

      # Add sim_uid_grid_new to sim_uid_grid
      sim_uid_grid_new %<>% dplyr::relocate("active", .after="to_run")
      sim_uid_grid <- rbind(sim_uid_grid, sim_uid_grid_new)

    }

  }

  sims_to_run <- which(sim_uid_grid$to_run)

  if (sim$vars$run_state=="pre run") {

    # Add batch_id column
    sim_uid_grid <- dplyr::left_join(
      sim_uid_grid,
      sim$internals$level_batch_map,
      by = "level_id"
    )
    sim_uid_grid$batch_id <- as.integer(as.factor(paste0(
      sim_uid_grid$batch_id, "-", sim_uid_grid$rep_id
    )))
    sim_uid_grid$batch_id_pre <- NULL

  } else {

    # Create placeholder/unused batch_id column
    batch_id <- rep(0, nrow(sim_uid_grid))
    batch_id[which(sim_uid_grid$to_run)] <- c(1:sum(sim_uid_grid$to_run))
    sim_uid_grid$batch_id <- batch_id

  }

  # Create new core_id column
  nc <- sim$config$n_cores
  sim_uid_grid$core_id <- 0
  if (is.na(nc) && running_on_ccs()) {
    sim_uid_grid$core_id[sims_to_run] <- c(1:length(sims_to_run))
  } else {
    if (is.na(nc) ||
        (!sim$config$parallel && !running_on_ccs())) {
      nc <- 1
    }
    if (is.na(nc)) { nc <- 1 }
    sim_uid_grid$core_id[sims_to_run] <-
      ((sim_uid_grid$batch_id[sims_to_run]-1)%%nc)+1
  }

  # Make sure there are no reps with active==F and to_run==T
  if (any(sim_uid_grid$to_run &
          !sim_uid_grid$active)) {
    stop("An unknown error occurred (CODE 103)")
  }

  attr(sim_uid_grid, "blank") <- F

  return(sim_uid_grid)

}



#' Calculate num_sim_total
#'
#' @param sim A simulation object of class \code{sim_obj}, usually created by
#'     \code{\link{new_sim}}
#' @return An integer representing how many replicates need to run
#' @note This may be incorrect if keep_errors=F
#' @noRd
num_sim_total <- function(sim) {

  return(sum(sim$internals$sim_uid_grid$to_run))

  # if (sim$vars$run_state=="pre run") {
  #   return(nrow(sim$levels_grid) * sim$config$num_sim)
  # } else {
  #   return(update_levels_grids(sim)$uids_to_run)
  # }

}



#' Calculate the sim$vars$run_state variable
#'
#' @param sim A simulation object of class \code{sim_obj}, usually created by
#'     \code{\link{new_sim}}
#' @return A character string representing the "run state"
#' @noRd
combine_original_with_update <- function(
  sim, results_new, results_complex_new, errors_new, warnings_new
) {

  # Note: a character string (e.g. "No errors") in the "new" objects is a
  #     placeholder denoting that there is nothing new to add, so it is treated
  #     the same as NULL
  if (!is.null(results_new) && !is.character(results_new)) {
    if (!is.character(sim$results)) {
      sim$results <- rbind(sim$results, results_new)
    } else {
      sim$results <- results_new
    }
    if (length(sim$results_complex)>0) {
      sim$results_complex <- c(sim$results_complex, results_complex_new)
    } else {
      sim$results_complex <- results_complex_new
    }
  }
  if (!is.null(errors_new) && !is.character(errors_new)) {
    if (!is.character(sim$errors)) {
      sim$errors <- rbind(sim$errors, errors_new)
    } else {
      sim$errors <- errors_new
    }
  }
  if (!is.null(warnings_new) && !is.character(warnings_new)) {
    if (!is.character(sim$warnings)) {
      sim$warnings <- rbind(sim$warnings, warnings_new)
    } else {
      sim$warnings <- warnings_new
    }
  }

  # If there was nothing to combine (e.g. sim$results/errors/warnings were reset
  #     to NULL when running on a cluster, or all rows were removed), set the
  #     character placeholders
  is_empty <- function(x) { is.null(x) || (is.data.frame(x) && nrow(x)==0) }
  if (is_empty(sim$results)) {
    sim$results <- "Errors detected in 100% of simulation replicates"
  }
  if (is_empty(sim$errors)) { sim$errors <- "No errors" }
  if (is_empty(sim$warnings)) { sim$warnings <- "No warnings" }

  return(sort_output(sim))

}



#' Calculate the sim$vars$run_state variable
#'
#' @param sim A simulation object of class \code{sim_obj}, usually created by
#'     \code{\link{new_sim}}
#' @return A character string representing the "run state"
#' @noRd
update_run_state <- function(sim) {

  if (is.character(sim$errors)) {
    return("run, no errors")
  } else if (is.character(sim$results)) {
    return("run, all errors")
  } else if (nrow(sim$results)>0 && nrow(sim$errors)>0) {
    return("run, some errors")
  } else {
    stop("An unknown error occurred (CODE 105)")
  }

}

#' Simple function that returns TRUE if the simulation is running on a CCS
#'
#' @return A Boolean
#' @noRd
running_on_ccs <- function() { as.logical(Sys.getenv("sim_run")!="") }



#' Copy objects visible from the new_sim() calling environment into sim$vars$env
#'
#' @description The simulation script is run within sim$vars$env. When running
#'     serially, objects that are not in sim$vars$env can still be found via R's
#'     usual scoping rules, but when running in parallel, only the objects in
#'     sim$vars$env are sent to the worker processes. To make all modes behave
#'     the same way, this function copies every object that is visible from the
#'     environment in which new_sim() was called into sim$vars$env. This
#'     includes objects in the calling environment itself, in any enclosing
#'     environments (e.g., when new_sim() is called inside a function), and in
#'     the global environment. If an object name appears in more than one of
#'     these environments, the innermost one is used, consistent with R's
#'     scoping rules. The search stops at the global environment. If a package
#'     namespace is reached first (e.g., if new_sim() is called within package
#'     code), its contents are skipped and the search continues with the global
#'     environment, mirroring R's lookup order. Simulation objects and objects
#'     named "L" are skipped.
#' @param sim A simulation object of class \code{sim_obj}, usually created by
#'     \code{\link{new_sim}}
#' @return NULL (invisibly); sim$vars$env is modified in place
#' @noRd
add_calling_objects <- function(sim) {

  env <- sim$internals$env_calling
  if (!is.environment(env)) { return(invisible(NULL)) }
  seen <- character(0)

  while (!identical(env, emptyenv()) && !identical(env, baseenv())) {
    # A package namespace is followed (via its imports and the base namespace)
    #     by the global environment; namespace contents are not copied, since
    #     they are available wherever the package is loaded
    if (isNamespace(env)) { env <- globalenv() }
    for (obj_name in setdiff(ls(env, all.names=T), seen)) {
      seen <- c(seen, obj_name)
      if (obj_name=="L") { next }
      # Skip objects that cannot be evaluated (e.g., a missing argument of the
      #     function in which new_sim() was called)
      obj <- tryCatch(get(x=obj_name, envir=env, inherits=FALSE),
                      error = function(e) { sim })
      if (!methods::is(obj, "sim_obj")) {
        assign(x=obj_name, value=obj, envir=sim$vars$env)
      }
    }
    if (identical(env, globalenv())) { break }
    env <- parent.env(env)
  }

  return(invisible(NULL))

}



#' Delete results/warnings/errors corresponding to inactive sim_uids
#'
#' @param sim A simulation object of class \code{sim_obj}, usually created by
#'     \code{\link{new_sim}}
#' @return A simulation object with inactive results/warnings/errors deleted
#' @noRd
delete_inactive_rwe <- function(sim) {

  inactive_uids <- sim$internals$sim_uid_grid$sim_uid[
    which(!sim$internals$sim_uid_grid$active)
  ]

  if (length(inactive_uids)>0) {
    if (!is.character(sim$results)) {
      sim$results <- sim$results[
        which(!(sim$results$sim_uid %in% inactive_uids)),
      ]
    }
    if (!is.character(sim$errors)) {
      sim$errors <- sim$errors[
        which(!(sim$errors$sim_uid %in% inactive_uids)),
      ]
    }
    if (!is.character(sim$warnings)) {
      sim$warnings <- sim$warnings[
        which(!(sim$warnings$sim_uid %in% inactive_uids)),
      ]
    }
    for (sim_uid in inactive_uids) {
      sim$results_complex[[paste0("sim_uid_",sim_uid)]] <- NULL
    }
  }

  return(sim)

}



#' Sort results, errors, warnings, and complex results
#'
#' @description Ensures that output is in the same order regardless of how the
#'     simulation was run (serially, in parallel, or on a cluster) and whether
#'     or not it was updated.
#' @param sim A simulation object of class \code{sim_obj}, usually created by
#'     \code{\link{new_sim}}
#' @return The simulation object, with results/errors/warnings sorted by
#'     level_id and rep_id, and complex results sorted by sim_uid
#' @noRd
sort_output <- function(sim) {

  for (key in c("results", "errors", "warnings")) {
    df <- sim[[key]]
    if (is.data.frame(df)) {
      df <- df[order(df$level_id, df$rep_id), , drop=FALSE]
      rownames(df) <- NULL
      sim[[key]] <- df
    }
  }

  if (length(sim$results_complex)>0) {
    uids <- as.numeric(sub("sim_uid_", "", names(sim$results_complex)))
    sim$results_complex <- sim$results_complex[order(uids)]
  }

  return(sim)

}



#' Make worker sessions resemble the main R session
#'
#' @description Attaches the packages that are attached in the main session
#'     (in the same order, so that masking is the same) and copies options, so
#'     that a simulation script behaves the same way in parallel as it does when
#'     run serially.
#' @param cl A cluster created by parallel::makeCluster
#' @param required Character vector of packages for which an error should be
#'     thrown if they cannot be loaded. Other attached packages are skipped if
#'     they can't be loaded (e.g., if loaded via devtools::load_all()).
#' @return NULL (invisibly)
#' @noRd
setup_workers <- function(cl, required) {

  # Note: search() lists the most recently attached package first
  pkgs <- grep("^package:", rev(search()), value=TRUE)
  pkgs <- unique(c(sub("^package:", "", pkgs), required))

  # Options related to the R session itself (rather than computation) are not
  #     copied, nor are options that are functions, calls, etc.
  opts <- options()
  opts <- opts[vapply(opts, function(o) { is.atomic(o) || is.list(o) },
                      logical(1))]
  opts <- opts[!(names(opts) %in% c("device", "echo", "editor", "pager",
                                    "browser", "error"))]

  setup <- function(libs, pkgs, required, opts) {
    .libPaths(libs)
    for (pkg in pkgs) {
      if (pkg %in% required) {
        library(pkg, character.only=TRUE)
      } else {
        suppressWarnings(suppressPackageStartupMessages(
          require(pkg, character.only=TRUE, quietly=TRUE)
        ))
      }
    }
    options(opts)
    return(NULL)
  }
  environment(setup) <- baseenv() # Avoids sending this environment to workers
  parallel::clusterCall(cl, setup, .libPaths(), pkgs, required, opts)

  return(invisible(NULL))

}



#' Mark replicates that had errors to be run again
#'
#' @description Used by update_sim() and update_sim_on_cluster() if
#'     keep_errors=FALSE. The errors and warnings corresponding to these
#'     replicates are removed, since they will be replaced when the replicates
#'     are run again.
#' @param sim A simulation object of class \code{sim_obj}, usually created by
#'     \code{\link{new_sim}}
#' @return The simulation object, with sim_uid_grid updated and old errors and
#'     associated warnings removed
#' @noRd
rerun_errors <- function(sim) {

  if (!is.data.frame(sim$errors)) { return(sim) }

  grid <- sim$internals$sim_uid_grid
  uids <- intersect(sim$errors$sim_uid, grid$sim_uid[grid$active])
  if (length(uids)==0) { return(sim) }

  # Remove old errors/warnings
  sim$errors <- sim$errors[!(sim$errors$sim_uid %in% uids),]
  if (nrow(sim$errors)==0) { sim$errors <- "No errors" }
  if (is.data.frame(sim$warnings)) {
    sim$warnings <- sim$warnings[!(sim$warnings$sim_uid %in% uids),]
    if (nrow(sim$warnings)==0) { sim$warnings <- "No warnings" }
  }

  # Mark replicates to be run and reassign them to cores
  sim$internals$sim_uid_grid$to_run[grid$sim_uid %in% uids] <- T
  sim$internals$sim_uid_grid <- update_sim_uid_grid(sim)
  sim$vars$num_sim_total <- num_sim_total(sim)

  return(sim)

}



#' Create or update level_batch_map association table
#'
#' @param sim A simulation object of class \code{sim_obj}, usually created by
#'     \code{\link{new_sim}}
#' @return An association table containing columns level_id and batch_id_pre; to
#'     add to sim$internals$level_batch_map
#' @noRd
update_level_batch_map <- function(sim) {

  if (!is.null(sim$config$batch_levels) && is.na(sim$config$batch_levels[1])) {
    batch_id_pre <- c(1:nrow(sim$levels_grid))
  } else if (is.null(sim$config$batch_levels)) {
    batch_id_pre <- rep(1,nrow(sim$levels_grid))
  } else {
    keys <- new.env()
    batch_id_pre <- rep(NA, nrow(sim$levels_grid))
    counter <- 1
    for (i in c(1:nrow(sim$levels_grid))) {
      key <- paste(unlist(lapply(sim$config$batch_levels, function(key) {
        paste0(key, "=", sim$levels_grid[i,key])
      })), collapse=";")
      if (is.null(keys[[key]])) {
        keys[[key]] <- counter
        batch_id_pre[i] <- counter
        counter <- counter + 1
      } else {
        batch_id_pre[i] <- keys[[key]]
      }
    }
  }

  return(data.frame(
    level_id = sim$levels_grid$level_id,
    batch_id_pre = batch_id_pre
  ))

}



#' Return list of disallowed names (for levels or return values)
#'
#' @return A character vector of disallowed names
#' @noRd
disallowed_names <- function() {

  c("sim_uid","level_id","rep_id","runtime","batch_id")

}

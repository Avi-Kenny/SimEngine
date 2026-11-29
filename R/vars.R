#' Access internal simulation variables
#'
#' @description This is a "getter function" that returns the value of an
#'     internal simulation variable. Do not change any of these variables
#'     manually.
#' @param sim A simulation object of class \code{sim_obj}, usually created by
#'     \code{\link{new_sim}}
#' @param var If this argument is omitted, \code{vars} will return a list
#'     containing all available internal variables. If this argument is
#'     provided, it should equal one of the following character strings:
#'     \itemize{
#'
#'     \item{\code{seed}: the simulation seed; see \code{\link{set_config}} for
#'     more info on seeds.}
#'
#'     \item{\code{env}: a reference to the environment in which individual
#'     simulation replicates are run (advanced)}
#'
#'     \item{\code{num_sim_total}: The total number of simulation replicates
#'     for the simulation. This is particularly useful when a simulation is
#'     being run in parallel on a cluster computing system as a job array and
#'     the user needs to know the range of task IDs.}
#'
#'     \item{\code{run_state}: A character string describing the "run state" of
#'     the simulation. This will equal one of the following: "pre run" (the
#'     simulation has not yet been run), "run, no errors" (the simulation ran
#'     and had no errors), "run, some errors" (the simulation ran and had some
#'     errors), "run, all errors" (the simulation ran and all replicates had
#'     errors).}
#'
#'     \item{\code{session_info}: The results of a call to utils::sessionInfo()
#'     that occures when \link{new_sim} is called.}
#'
#'     \item{\code{start_time}: The time at which the simulation started
#'     running. When running on a cluster computing system, this is the time at
#'     which the \code{first} block started. If the simulation is updated (via
#'     \code{\link{update_sim}} or \code{\link{update_sim_on_cluster}}), this
#'     remains the start time of the original run.}
#'
#'     \item{\code{end_time}: The time at which the simulation finished running.
#'     When running on a cluster computing system, this is the time at which
#'     the results were compiled in the \code{last} block (before the
#'     \code{last} code is run). If the simulation is updated, this is the
#'     time at which the most recent update finished.}
#'
#'     \item{\code{total_runtime}: The total runtime of the simulation, in
#'     seconds. When running on a cluster computing system, this is the time
#'     between the start of the \code{first} block and the end of the
#'     compilation of results in the \code{last} block (so it includes any time
#'     that jobs spent waiting in the queue). If the simulation is updated, the
#'     runtime of each update is added to this value; since time between runs
#'     is excluded, this may be less than the difference between
#'     \code{end_time} and \code{start_time}.}
#'
#'    }
#' @return The value of the internal variable.
#' @examples
#' sim <- new_sim()
#' sim %<>% set_levels(n = c(10, 100, 1000))
#' sim %<>% set_config(num_sim=10)
#' print(vars(sim, "seed"))
#' print(vars(sim, "env"))
#' print(vars(sim, "num_sim_total"))
#' @export
vars <- function(sim, var) {
  UseMethod("vars")
}

#' @export
vars.sim_obj <- function(sim, var) {

  # Error handling
  if (!missing(var)) {

    valid_vars <- c("seed", "env", "num_sim_total", "run_state", "session_info",
                    "start_time", "end_time", "total_runtime")
    handle_errors(var, "is.in", other=valid_vars)
  }

  # Parse list of variables
  v <- sim$vars
  if (!missing(var)) { v <- v[[var]] }

  return (v)

}

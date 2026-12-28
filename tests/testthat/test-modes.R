### Behavior should be the same in all three modes ###
# (local serial, local parallel, and cluster)

# Runs the same code in each mode and returns the resulting simulation objects.
#     `run_code` and `update_code` are expressions that call run_on_cluster()
#     and update_sim_on_cluster(), respectively; these can use the functions
#     `cfg` (sets the mode) and `get_sim` (loads the previous simulation).
#     `between` is run before the update.
cm_modes <- function(run_code, update_code=NULL, between=function() {},
                     n_update_tasks=2) {

  sims <- list()
  on.exit({
    Sys.setenv(sim_run="", SLURM_ARRAY_TASK_ID="")
    unlink(c("sim.rds", "sim_results", "sim_local.rds"), recursive=TRUE)
  })

  # Each evaluation uses a new environment, to imitate separate R sessions
  evaluate <- function(code, parallel) {
    e <- new.env(parent=globalenv())
    helpers <- new.env(parent=globalenv())
    helpers$cfg <- function(sim, ...) {
      set_config(sim, ..., parallel=parallel, n_cores=2, seed=1,
                 progress_bar=FALSE)
    }
    helpers$get_sim <- function() {
      readRDS(ifelse(file.exists("sim.rds"), "sim.rds", "sim_local.rds"))
    }
    parent.env(e) <- helpers
    suppressMessages(eval(code, e))
    return(e$sim)
  }

  for (mode in c("serial", "parallel", "cluster")) {
    for (code in list(run_code, update_code)) {
      if (is.null(code)) { next }
      if (identical(code, update_code)) { between() }
      if (mode=="cluster") {
        n_tasks <- ifelse(identical(code, update_code), n_update_tasks, 2)
        stages <- c("first", rep("main", n_tasks), "last")
        tids <- c("", seq_len(n_tasks), "")
        for (i in seq_along(stages)) {
          Sys.setenv(sim_run=stages[i], SLURM_ARRAY_TASK_ID=tids[i])
          evaluate(code, FALSE)
        }
        Sys.setenv(sim_run="", SLURM_ARRAY_TASK_ID="")
        sim <- readRDS("sim.rds")
      } else {
        sim <- evaluate(code, mode=="parallel")
        saveRDS(sim, "sim_local.rds")
      }
    }
    sims[[mode]] <- sim
  }

  return(sims)

}

# Checks that output is identical, including the order of rows
cm_expect_same <- function(sims) {
  output <- lapply(sims, function(sim) {
    rm_runtime <- function(x) {
      if (is.data.frame(x)) { x$runtime <- NULL }
      return(x)
    }
    list(
      results = rm_runtime(sim$results),
      errors = rm_runtime(sim$errors),
      warnings = rm_runtime(sim$warnings),
      complex = sim$results_complex,
      run_state = sim$vars$run_state
    )
  })
  expect_equal(output$parallel, output$serial)
  expect_equal(output$cluster, output$serial)
}

test_that("Output is the same in all modes, including after an update", {
  sims <- cm_modes(
    quote(run_on_cluster(
      first = {
        sim <- new_sim()
        sim %<>% set_levels(n=c(1,2,3), k=c("a","b"))
        sim %<>% cfg(num_sim=3)
        sim %<>% set_script(function() {
          if (L$n>1) { warning("w") }
          if (L$n==3) { stop("boom") }
          list(y=rnorm(1), .complex=list(n=L$n))
        })
      },
      main = { sim %<>% run() },
      last = {},
      cluster_config = list(js="slurm")
    )),
    quote(update_sim_on_cluster(
      first = {
        sim <- get_sim()
        sim %<>% set_levels(n=c(1,2,3,4), k=c("a","b"))
        sim %<>% cfg(num_sim=4)
      },
      main = { sim %<>% update_sim() },
      last = {},
      cluster_config = list(js="slurm")
    ))
  )
  cm_expect_same(sims)
  r <- sims$serial$results
  expect_equal(nrow(r), 24)
  expect_equal(order(r$level_id, r$rep_id), 1:24)
  expect_equal(nrow(sims$serial$errors), 8)
})

test_that("Removing all errors has the same effect in all modes", {
  sims <- cm_modes(
    quote(run_on_cluster(
      first = {
        sim <- new_sim()
        sim %<>% set_levels(n=c(1,2))
        sim %<>% cfg(num_sim=2)
        sim %<>% set_script(function() {
          if (L$n==2) { stop("boom") }
          list(y=1)
        })
      },
      main = { sim %<>% run() },
      last = {},
      cluster_config = list(js="slurm")
    )),
    quote(update_sim_on_cluster(
      first = { sim <- get_sim(); sim %<>% set_levels(n=1) },
      main = { sim %<>% update_sim() },
      last = {},
      cluster_config = list(js="slurm")
    )),
    n_update_tasks = 0
  )
  cm_expect_same(sims)
  expect_equal(sims$serial$errors, "No errors")
  expect_equal(sims$serial$vars$run_state, "run, no errors")
})

test_that("Objects created after set_script() are available in all modes", {
  sims <- cm_modes(quote(run_on_cluster(
    first = {
      cm_val <- 1
      sim <- new_sim()
      sim %<>% cfg(num_sim=2)
      sim %<>% set_script(function() { list(y=cm_late(cm_val)) })
      cm_late <- function(x) { x }
      cm_val <- 7
    },
    main = { sim %<>% run() },
    last = {},
    cluster_config = list(js="slurm")
  )))
  cm_expect_same(sims)
  expect_equal(sims$serial$results$y, c(7,7))
})

test_that("Redefined functions are used when updating in all modes", {
  on.exit(rm("cm_fn", envir=globalenv()))
  sims <- cm_modes(
    quote({
      assign("cm_fn", function(x) {
        if (x==2) { stop("boom") }
        return(1)
      }, envir=globalenv())
      run_on_cluster(
        first = {
          sim <- new_sim()
          sim %<>% set_levels(n=c(1,2))
          sim %<>% cfg(num_sim=1)
          sim %<>% set_script(function() { list(y=cm_fn(L$n)) })
        },
        main = { sim %<>% run() },
        last = {},
        cluster_config = list(js="slurm")
      )
    }),
    quote(update_sim_on_cluster(
      first = { sim <- get_sim(); sim %<>% cfg(num_sim=2) },
      main = { sim %<>% update_sim() },
      last = {},
      cluster_config = list(js="slurm"),
      keep_errors = FALSE
    )),
    between = function() {
      assign("cm_fn", function(x) { 100 }, envir=globalenv())
    }
  )
  cm_expect_same(sims)
  expect_equal(sims$serial$results$y, c(1,100,100,100))
  expect_equal(sims$serial$errors, "No errors")
})

test_that("Attached packages and options are used when running in parallel", {
  attached <- "package:MASS" %in% search()
  library(MASS)
  old_opts <- options(contrasts=c("contr.sum", "contr.poly"), cm_option=5)
  on.exit({
    options(old_opts)
    if (!attached) { detach("package:MASS") }
  })
  sims <- cm_modes(quote(run_on_cluster(
    first = {
      sim <- new_sim()
      sim %<>% cfg(num_sim=2)
      sim %<>% set_script(function() {
        dat <- data.frame(g=factor(rep(1:2,5)), v=rnorm(10))
        list(a=mvrnorm(1,0,1)[1], b=unname(coef(lm(v~g, data=dat))[2]),
             c=getOption("cm_option"))
      })
    },
    main = { sim %<>% run() },
    last = {},
    cluster_config = list(js="slurm")
  )))
  cm_expect_same(sims)
  expect_equal(sims$serial$results$c, c(5,5))
})

test_that("The correct environment is used by use_method()", {
  for (par in c(FALSE, TRUE)) {
    f <- function() {
      cm_method <- function() { 1 }
      sim <- new_sim()
      sim %<>% set_config(num_sim=2, parallel=par, n_cores=2,
                          progress_bar=FALSE)
      sim %<>% set_script(function() { list(y=use_method("cm_method")) })
      return(sim)
    }
    sim <- f()

    # Another simulation object was created
    other <- new_sim()
    sim %<>% run()
    expect_equal(sim$errors, "No errors")

    # The global reference doesn't exist, as in a new R session
    rm("..env", envir=globalenv())
    sim %<>% set_config(num_sim=3)
    sim %<>% update_sim()
    expect_equal(sim$results$y, c(1,1,1))
  }
})

test_that("Specifying keep_errors within `main` on a cluster is an error", {
  on.exit({
    Sys.setenv(sim_run="")
  })
  sim <- new_sim()
  sim %<>% set_config(num_sim=1, progress_bar=FALSE)
  sim %<>% set_script(function() { stop("boom") })
  sim %<>% run()
  Sys.setenv(sim_run="main")
  expect_error(update_sim(sim, keep_errors=FALSE),
               "specified as an argument to update_sim_on_cluster()")
})

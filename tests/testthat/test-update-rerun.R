### Replicates that are removed and added back; keep_errors=FALSE ###

ur_sim <- function(parallel=FALSE) {
  sim <- new_sim()
  sim %<>% set_levels(alpha=c(1,2,3))
  sim %<>% set_config(num_sim=4, seed=1, progress_bar=FALSE,
                      parallel=parallel, n_cores=2)
  sim %<>% set_script(function() {
    list(y=rnorm(1), .complex=list(a=L$alpha))
  })
  return(sim)
}
ur_sort <- function(df) {
  df <- df[order(df$sim_uid), names(df)!="runtime"]
  rownames(df) <- NULL
  return(df)
}

test_that("replicates removed and added back before run() are run", {
  sim <- ur_sim()
  sim %<>% set_config(num_sim=2)
  sim %<>% set_levels(alpha=1)
  sim %<>% set_levels(alpha=c(1,2,3))
  sim %<>% set_config(num_sim=4)
  expect_equal(vars(sim, "num_sim_total"), 12)
  sim %<>% run()
  expect_equal(nrow(sim$results), 12)
})

test_that("replicates removed and added back after update_sim() are run", {
  for (par in c(FALSE, TRUE)) {
    sim <- ur_sim(par) %>% run()
    original <- ur_sort(sim$results)

    # Levels
    sim %<>% set_levels(alpha=c(1,2))
    sim %<>% update_sim()
    expect_equal(nrow(sim$results), 8)
    sim %<>% set_levels(alpha=c(1,2,3))
    expect_equal(vars(sim, "num_sim_total"), 4)
    sim %<>% update_sim()
    expect_equal(ur_sort(sim$results), original)
    expect_equal(get_complex(sim, 12)$a, 3)
    expect_equal(length(sim$results_complex), 12)

    # Replicates
    sim %<>% set_config(num_sim=1)
    sim %<>% update_sim()
    expect_equal(nrow(sim$results), 3)
    sim %<>% set_config(num_sim=4)
    sim %<>% update_sim()
    expect_equal(ur_sort(sim$results), original)
  }
})

test_that("replicates are not rerun if results were never deleted", {
  sim <- ur_sim() %>% run()
  original <- sim$results
  sim %<>% set_levels(alpha=1)
  sim %<>% set_levels(alpha=c(1,2,3))
  expect_equal(vars(sim, "num_sim_total"), 0)
  sim %<>% update_sim()
  expect_equal(sim$results, original)
})

test_that("levels with errors can be removed and added back", {
  bad <- 2
  sim <- new_sim()
  sim %<>% set_levels(alpha=c(1,2))
  sim %<>% set_config(num_sim=2, progress_bar=FALSE)
  sim %<>% set_script(function() {
    if (L$alpha==bad) { stop("boom") }
    list(y=L$alpha)
  })
  sim %<>% run()
  sim %<>% set_levels(alpha=1)
  sim %<>% update_sim()
  bad <- 0
  sim %<>% set_levels(alpha=c(1,2))
  sim %<>% update_sim()
  expect_equal(nrow(sim$results), 4)
  expect_equal(sim$errors, "No errors")
  expect_equal(sim$vars$run_state, "run, no errors")
})

test_that("update_sim(keep_errors=FALSE) reruns replicates with errors", {
  for (par in c(FALSE, TRUE)) {
    bad <- c(2,3)
    sim <- new_sim()
    sim %<>% set_levels(alpha=c(1,2,3))
    sim %<>% set_config(num_sim=3, progress_bar=FALSE, parallel=par, n_cores=2)
    sim %<>% set_script(function() {
      if (L$alpha!=2) { warning("careful") }
      if (L$alpha %in% bad) { stop("boom") }
      list(y=rnorm(1))
    })
    sim %<>% run()
    y1 <- sim$results$y
    expect_equal(nrow(sim$errors), 6)
    expect_equal(nrow(sim$warnings), 6)

    # Default behavior: errors are not rerun
    bad <- 3
    sim2 <- update_sim(sim)
    expect_equal(nrow(sim2$errors), 6)

    # Some errors fixed
    sim %<>% update_sim(keep_errors=FALSE)
    expect_equal(nrow(sim$results), 6)
    expect_equal(sim$results$y[sim$results$alpha==1], y1)
    expect_equal(sim$errors$alpha, c(3,3,3))
    expect_equal(nrow(sim$warnings), 6)
    expect_equal(anyDuplicated(sim$warnings$sim_uid), 0)
    expect_equal(sim$vars$run_state, "run, some errors")

    # Remaining errors fixed, while also adding replicates
    bad <- 0
    sim %<>% set_config(num_sim=4)
    sim %<>% update_sim(keep_errors=FALSE)
    expect_equal(nrow(sim$results), 12)
    expect_equal(anyDuplicated(sim$results$sim_uid), 0)
    expect_equal(sim$errors, "No errors")
    expect_equal(sim$vars$run_state, "run, no errors")
  }
})

test_that("update_sim(keep_errors=FALSE) works if all replicates had errors", {
  bad <- TRUE
  sim <- new_sim()
  sim %<>% set_config(num_sim=2, progress_bar=FALSE)
  sim %<>% set_script(function() { if (bad) { stop("boom") }; list(y=1) })
  sim %<>% run()
  sim %<>% update_sim(keep_errors=FALSE)
  expect_equal(nrow(sim$errors), 2)
  expect_equal(sim$vars$run_state, "run, all errors")
  bad <- FALSE
  sim %<>% update_sim(keep_errors=FALSE)
  expect_equal(nrow(sim$results), 2)
  expect_equal(sim$vars$run_state, "run, no errors")
})

# update_sim_on_cluster(); the error is fixed by correcting a level value. The
#     helper function is also redefined, but the version stored in the simulation
#     object when it was originally run should be used (this is intentional)
ur_run_c <- function() {
  ur_helper <- function(x) { if (is.na(x)) { stop("boom") }; x }
  run_on_cluster(
    first = {
      sim <- new_sim()
      sim %<>% set_levels(alpha=list("a"=list(v=1), "b"=list(v=NA)))
      sim %<>% set_config(num_sim=2, progress_bar=FALSE)
      sim %<>% set_script(function() { list(y=ur_helper(L$alpha$v)) })
    },
    main = { sim %<>% run() },
    last = {},
    cluster_config = list(js="slurm")
  )
  if (Sys.getenv("sim_run")=="") { return(sim) }
}
ur_update_c <- function(sim_old=NULL, keep_errors=FALSE) {
  ur_helper <- function(x) { 100 }
  update_sim_on_cluster(
    first = {
      if (is.null(sim_old)) { sim <- readRDS("sim.rds") } else {
        sim <- sim_old
        rm(sim_old)
      }
      sim %<>% set_levels(alpha=list("a"=list(v=1), "b"=list(v=2)))
    },
    main = { sim %<>% update_sim() },
    last = {},
    cluster_config = list(js="slurm"),
    keep_errors = keep_errors
  )
  if (Sys.getenv("sim_run")=="") { return(sim) }
}
ur_stage <- function(fn, stage, tid="") {
  Sys.setenv(sim_run=stage, SLURM_ARRAY_TASK_ID=as.character(tid))
  on.exit(Sys.setenv(sim_run="", SLURM_ARRAY_TASK_ID=""))
  fn()
}

test_that("update_sim_on_cluster(keep_errors=FALSE) works on a cluster", {
  on.exit(unlink(c("sim.rds", "sim_results"), recursive=TRUE))
  ur_stage(ur_run_c, "first")
  for (i in 1:4) { ur_stage(ur_run_c, "main", i) }
  ur_stage(ur_run_c, "last")
  expect_equal(nrow(readRDS("sim.rds")$errors), 2)

  ur_stage(ur_update_c, "first")
  expect_equal(vars(readRDS("sim.rds"), "num_sim_total"), 2)
  for (i in 1:2) { ur_stage(ur_update_c, "main", i) }
  ur_stage(ur_update_c, "last")
  sim <- readRDS("sim.rds")
  expect_equal(sort(sim$results$y), c(1,1,2,2))
  expect_equal(sim$errors, "No errors")
  expect_equal(sim$vars$run_state, "run, no errors")
})

test_that("update_sim_on_cluster(keep_errors=FALSE) works locally", {
  Sys.setenv(sim_run="")
  sim <- ur_run_c()
  expect_equal(nrow(sim$errors), 2)
  expect_equal(nrow(ur_update_c(sim, keep_errors=TRUE)$errors), 2)
  sim <- ur_update_c(sim)
  expect_equal(sort(sim$results$y), c(1,1,2,2))
  expect_equal(sim$errors, "No errors")
})

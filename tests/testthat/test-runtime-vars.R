### start_time, end_time, and total_runtime ###

rt_script <- function() { Sys.sleep(0.05); list(x=1) }

test_that("runtime variables are cumulative after update_sim()", {
  sim <- new_sim()
  sim %<>% set_config(num_sim=2, progress_bar=FALSE)
  sim %<>% set_script(rt_script)
  sim %<>% run()
  v1 <- sim$vars
  expect_true(v1$total_runtime>0)
  expect_true(v1$end_time>=v1$start_time)
  Sys.sleep(0.2)
  sim %<>% set_config(num_sim=4)
  sim %<>% update_sim()
  v2 <- sim$vars
  expect_identical(v2$start_time, v1$start_time)
  expect_true(v2$end_time>v1$end_time)
  expect_true(v2$total_runtime>v1$total_runtime)
  # Time between the run and the update is excluded from total_runtime
  expect_true(v2$total_runtime <
                as.numeric(difftime(v2$end_time, v2$start_time, units="secs")))
})

# Simulate running on a cluster
rt_last_vars <- NULL
rt_run_c <- function(last_error=FALSE) {
  run_on_cluster(
    first = {
      sim <- new_sim()
      sim %<>% set_config(num_sim=2)
      sim %<>% set_script(rt_script)
    },
    main = { sim %<>% run() },
    last = {
      rt_last_vars <<- sim$vars
      if (last_error) { stop("Error in 'last'") }
    },
    cluster_config = list(js="slurm")
  )
}
rt_update_c <- function() {
  update_sim_on_cluster(
    first = {
      sim <- readRDS("sim.rds")
      sim %<>% set_config(num_sim=4)
    },
    main = { sim %<>% update_sim() },
    last = { rt_last_vars <<- sim$vars },
    cluster_config = list(js="slurm")
  )
}
rt_cluster <- function(fn, tids, ...) {
  Sys.setenv(SLURM_ARRAY_TASK_ID="")
  Sys.setenv(sim_run="first")
  fn(...)
  Sys.setenv(sim_run="main")
  for (tid in tids) {
    Sys.setenv(SLURM_ARRAY_TASK_ID=as.character(tid))
    fn(...)
  }
  Sys.setenv(SLURM_ARRAY_TASK_ID="")
  Sys.setenv(sim_run="last")
  try(fn(...), silent=TRUE)
  Sys.setenv(sim_run="")
  return(readRDS("sim.rds"))
}

test_that("runtime variables are computed on a cluster, including updates", {
  on.exit({
    Sys.setenv(sim_run="", SLURM_ARRAY_TASK_ID="")
    unlink(c("sim.rds", "sim_results"), recursive=TRUE)
  })
  invisible(utils::capture.output({

    # Run
    sim <- rt_cluster(rt_run_c, 1:2)
    v1 <- sim$vars
    expect_s3_class(v1$start_time, "POSIXct")
    expect_s3_class(v1$end_time, "POSIXct")
    expect_true(v1$total_runtime>0)
    expect_equal(v1$total_runtime,
                 as.numeric(difftime(v1$end_time, v1$start_time, units="secs")))
    expect_null(sim$internals$job_start_time)

    # Variables are available within the 'last' block
    expect_identical(rt_last_vars$end_time, v1$end_time)
    expect_identical(rt_last_vars$total_runtime, v1$total_runtime)

    # Update
    Sys.sleep(0.2)
    sim <- rt_cluster(rt_update_c, 1:2)
    v2 <- sim$vars
    expect_identical(v2$start_time, v1$start_time)
    expect_true(v2$end_time>v1$end_time)
    expect_true(v2$total_runtime>v1$total_runtime)
    expect_true(v2$total_runtime <
                  as.numeric(difftime(v2$end_time, v2$start_time,
                                      units="secs")))
    expect_identical(rt_last_vars$total_runtime, v2$total_runtime)

    # Variables are saved even if the 'last' code has an error
    sim <- rt_cluster(rt_run_c, 1:2, last_error=TRUE)
    expect_s3_class(sim$vars$end_time, "POSIXct")
    expect_true(sim$vars$total_runtime>0)

  }))
})

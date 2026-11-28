### get_complex() ###

# Simulation script that returns complex data that can be checked against the
#     level values
cx_script <- function() {
  list(s = L$alpha+L$beta, .complex = list(vec = c(L$alpha, L$beta)))
}

cx_sim <- function(parallel=FALSE) {
  sim <- new_sim()
  sim %<>% set_levels(alpha=c(2,3), beta=c(4,5))
  sim %<>% set_config(num_sim=2, parallel=parallel, n_cores=2,
                      progress_bar=FALSE)
  sim %<>% set_script(cx_script)
  return(sim)
}

# Returns TRUE if get_complex() returns the correct data for every replicate in
#     sim$results, and there is no complex data for any other replicate
cx_ok <- function(sim) {
  r <- sim$results
  ok <- sapply(r$sim_uid, function(u) {
    i <- which(r$sim_uid==u)
    cx <- get_complex(sim, u)
    identical(cx$vec, c(r$alpha[i], r$beta[i])) &&
      identical(cx$sim_uid, u) &&
      identical(cx$rep_id, r$rep_id[i]) &&
      identical(cx$level_id, r$level_id[i]) &&
      identical(cx$alpha, r$alpha[i]) &&
      identical(cx$beta, r$beta[i])
  })
  all(ok) && setequal(names(sim$results_complex), paste0("sim_uid_", r$sim_uid))
}

test_that("get_complex() works (local, serial and parallel)", {
  sim <- cx_sim() %>% run()
  expect_true(cx_ok(sim))
  expect_equal(length(sim$results_complex), 8)
  sim <- cx_sim(parallel=TRUE) %>% run()
  expect_true(cx_ok(sim))
})

test_that("get_complex() works after update_sim()", {

  # Add replicates
  sim <- cx_sim() %>% run()
  sim %<>% set_config(num_sim=3)
  sim %<>% update_sim()
  expect_equal(nrow(sim$results), 12)
  expect_true(cx_ok(sim))

  # Add a level
  sim %<>% set_levels(alpha=c(2,3,4), beta=c(4,5))
  sim %<>% update_sim()
  expect_equal(nrow(sim$results), 18)
  expect_true(cx_ok(sim))

  # Remove a level and replicates
  removed_uid <- sim$results$sim_uid[sim$results$alpha==2][1]
  sim %<>% set_levels(alpha=c(3,4), beta=c(4,5))
  sim %<>% set_config(num_sim=2)
  sim %<>% update_sim()
  expect_equal(nrow(sim$results), 8)
  expect_true(cx_ok(sim))
  expect_error(get_complex(sim, removed_uid),
               paste0("There is no result corresponding to sim_uid=",
                      removed_uid, "."))

  # In parallel
  sim <- cx_sim(parallel=TRUE) %>% run()
  sim %<>% set_config(num_sim=3)
  sim %<>% update_sim()
  expect_equal(nrow(sim$results), 12)
  expect_true(cx_ok(sim))

})

# Simulate running on a cluster
cx_run_c <- function() {
  run_on_cluster(
    first = {
      sim <- new_sim()
      sim %<>% set_levels(alpha=c(2,3), beta=c(4,5))
      sim %<>% set_config(num_sim=2)
      sim %<>% set_script(cx_script)
    },
    main = { sim %<>% run() },
    last = {},
    cluster_config = list(js="slurm")
  )
}
cx_update_c <- function() {
  update_sim_on_cluster(
    first = {
      sim <- readRDS("sim.rds")
      sim %<>% set_config(num_sim=3)
      sim %<>% set_levels(alpha=c(2,3,4), beta=c(4,5))
    },
    main = { sim %<>% update_sim() },
    last = {},
    cluster_config = list(js="slurm")
  )
}
cx_update_c2 <- function() {
  update_sim_on_cluster(
    first = {
      sim <- readRDS("sim.rds")
      sim %<>% set_levels(alpha=c(3,4), beta=c(4,5))
    },
    main = { sim %<>% update_sim() },
    last = {},
    cluster_config = list(js="slurm")
  )
}
cx_cluster <- function(fn, n_tasks) {
  Sys.setenv(SLURM_ARRAY_TASK_ID="")
  Sys.setenv(sim_run="first")
  fn()
  Sys.setenv(sim_run="main")
  for (tid in seq_len(n_tasks)) {
    Sys.setenv(SLURM_ARRAY_TASK_ID=as.character(tid))
    fn()
  }
  Sys.setenv(SLURM_ARRAY_TASK_ID="")
  Sys.setenv(sim_run="last")
  fn()
  Sys.setenv(sim_run="")
  return(readRDS("sim.rds"))
}

test_that("get_complex() works on a cluster, including after updating", {
  on.exit({
    Sys.setenv(sim_run="", SLURM_ARRAY_TASK_ID="")
    unlink(c("sim.rds", "sim_results"), recursive=TRUE)
  })
  invisible(utils::capture.output({

    sim <- cx_cluster(cx_run_c, 8)
    expect_equal(nrow(sim$results), 8)
    expect_true(cx_ok(sim))

    # Add replicates and a level (18 total; 10 new)
    sim <- cx_cluster(cx_update_c, 10)
    expect_equal(nrow(sim$results), 18)
    expect_true(cx_ok(sim))

    # Remove a level (no new replicates to run)
    sim <- cx_cluster(cx_update_c2, 0)
    expect_equal(nrow(sim$results), 12)
    expect_true(cx_ok(sim))

  }))
})

test_that("complex data is kept when not all replicates return it", {
  sim <- new_sim()
  sim %<>% set_levels(n=1:3)
  sim %<>% set_config(progress_bar=FALSE)
  sim %<>% set_script(function() {
    if (L$n==1) { list(x=1) } else { list(x=2, .complex=list(v=L$n)) }
  })
  sim %<>% run()
  expect_equal(names(sim$results_complex), c("sim_uid_2", "sim_uid_3"))
  expect_equal(get_complex(sim, 3)$v, 3)
  expect_error(get_complex(sim, 1),
               "There is no result corresponding to sim_uid=1.")
})

test_that("complex data is kept when some replicates have errors", {
  sim <- new_sim()
  sim %<>% set_levels(n=1:3)
  sim %<>% set_config(progress_bar=FALSE)
  sim %<>% set_script(function() {
    if (L$n==1) { stop("boom") } else { list(x=2, .complex=list(v=L$n)) }
  })
  sim %<>% run()
  expect_equal(names(sim$results_complex), c("sim_uid_2", "sim_uid_3"))
  expect_equal(get_complex(sim, 2)$v, 2)
})

test_that("a non-list .complex value causes a replicate error", {
  sim <- new_sim()
  sim %<>% set_config(num_sim=2, progress_bar=FALSE)
  sim %<>% set_script(function() { list(x=1, .complex=c(1,2,3)) })
  sim %<>% run()
  expect_equal(sim$results, "Errors detected in 100% of simulation replicates")
  expect_equal(sim$errors$message[1], "The value of `.complex` must be a list.")
  sim <- new_sim()
  sim %<>% set_config(num_sim=2, progress_bar=FALSE, stop_at_error=TRUE)
  sim %<>% set_script(function() { list(x=1, .complex=c(1,2,3)) })
  expect_error(run(sim), "The value of `.complex` must be a list.")
})

test_that("get_complex() error handling", {
  sim <- cx_sim()
  expect_error(get_complex(sim, 1), "Simulation has not been run yet.")
  sim %<>% set_script(function() { list(x=1) })
  sim %<>% run()
  expect_error(get_complex(sim, 1),
               "This simulation does not have any complex return data.")
  sim <- cx_sim() %>% run()
  expect_error(get_complex(sim, 99),
               "There is no result corresponding to sim_uid=99.")
  sim <- cx_sim()
  sim %<>% set_script(function() { stop("boom") })
  sim %<>% run()
  expect_error(get_complex(sim, 1), "100% of simulations had errors.")
})

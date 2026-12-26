### Objects visible from the new_sim() calling environment ###

# These objects are created in the global environment (as a user would) so that
#     they are only reachable via the global environment
assign("go_inner", function(x) { x * 10 }, envir=globalenv())
assign("go_helper", function(x) { go_inner(x) + 1 }, envir=globalenv())
assign("go_data", 100, envir=globalenv())
assign("go_shadow", "global", envir=globalenv())

go_ok <- function(sim) {
  is.character(sim$errors) && !is.character(sim$results)
}

for (par in c(FALSE, TRUE)) {

  mode <- ifelse(par, "parallel", "serial")

  test_that(paste0("global objects are available when new_sim() is called ",
                   "inside a function (", mode, ")"), {
    # Mirrors the setup in GitHub issue #99, including a `...` argument
    run_simulation <- function(...) {
      sim <- new_sim()
      sim %<>% set_levels(n=c(1,2))
      sim %<>% set_config(num_sim=2, parallel=par, n_cores=2,
                          progress_bar=FALSE)
      sim %<>% set_script(function() {
        list(y = go_helper(L$n) + go_data)
      })
      sim %<>% run()
      return(sim)
    }
    sim <- run_simulation(a=1)
    expect_true(go_ok(sim))
    expect_equal(sort(unique(sim$results$y)), c(111, 121))
  })

  test_that(paste0("objects in enclosing function environments are available,",
                   " and inner objects take precedence (", mode, ")"), {
    outer <- function() {
      go_outer_data <- 5
      go_shadow <- "outer"
      inner <- function(unused_arg) {
        go_shadow <- "inner"
        sim <- new_sim()
        sim %<>% set_config(num_sim=2, parallel=par, n_cores=2,
                            progress_bar=FALSE)
        sim %<>% set_script(function() {
          list(y = go_outer_data, s = go_shadow)
        })
        sim %<>% run()
        return(sim)
      }
      inner()
    }
    sim <- outer()
    expect_true(go_ok(sim))
    expect_equal(sim$results$y, c(5, 5))
    expect_equal(sim$results$s, c("inner", "inner"))
  })

  test_that(paste0("objects created or changed after set_script() are used (",
                   mode, ")"), {
    f <- function() {
      sim <- new_sim()
      sim %<>% set_config(num_sim=2, parallel=par, n_cores=2,
                          progress_bar=FALSE)
      sim %<>% set_script(function() {
        list(y = go_late_fn(go_late_val))
      })
      go_late_fn <- function(x) { x + 1 }
      go_late_val <- 1
      sim %<>% run()
      r1 <- sim$results$y
      go_late_val <- 10
      sim %<>% set_config(num_sim=3)
      sim %<>% update_sim()
      list(r1 = r1, r2 = sim$results$y[sim$results$rep_id==3])
    }
    res <- f()
    expect_equal(res$r1, c(2, 2))
    expect_equal(res$r2, 11)
  })

}

rm(go_inner, go_helper, go_data, go_shadow, envir=globalenv())

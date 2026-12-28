# Changelog

## SimEngine 1.4.0

CRAN release: 2024-04-04

#### Major changes

- Substantial updates to the package documentation, including both the
  vignettes and the function reference.

#### Minor changes

- Deprecated the use of the `add_to_tid` environment variable in
  [`run_on_cluster()`](https://avi-kenny.github.io/SimEngine/reference/run_on_cluster.md).
- Additional error handling to prevent invalid names.
- Fixed the progress bar, which jumped from 0% to 100% or was not
  displayed when running in parallel; the `pbapply` dependency was
  removed in favor of built-in progress bar code. See
  <https://github.com/Avi-Kenny/SimEngine/issues/83>.
- Sped up the setting of replicate seeds (and the lookup of replicate
  information), which previously took time proportional to the square of
  the number of replicates and dominated the runtime of simulations with
  very large numbers of replicates. Seeds are unchanged, so results are
  identical to those of previous versions. See
  <https://github.com/Avi-Kenny/SimEngine/issues/97>.
- Fixed bugs related to complex return data: complex data was discarded
  if the first replicate did not return any, and a `.complex` value that
  was not a list caused
  [`run()`](https://avi-kenny.github.io/SimEngine/reference/run.md) to
  fail after all replicates had finished (this is now treated as an
  error in the replicate). Added unit tests for
  [`get_complex()`](https://avi-kenny.github.io/SimEngine/reference/get_complex.md),
  including on a cluster and after updating a simulation. See
  <https://github.com/Avi-Kenny/SimEngine/issues/89>.
- Fixed the `end_time` and `total_runtime` variables when running on a
  cluster; these are now available within the `last` block and are saved
  even if the `last` code has an error. When a simulation is updated
  (locally or on a cluster), `start_time` remains the start time of the
  original run, `end_time` is the end time of the most recent update,
  and the runtime of the update is added to `total_runtime`. See
  <https://github.com/Avi-Kenny/SimEngine/issues/86>.
- When running in parallel, global objects (and objects in enclosing
  function environments) are now available to the simulation script when
  [`new_sim()`](https://avi-kenny.github.io/SimEngine/reference/new_sim.md)
  is called inside a function; previously this only worked when running
  serially. Objects are now also refreshed when
  [`run()`](https://avi-kenny.github.io/SimEngine/reference/run.md) is
  called, so objects created or changed after
  [`set_script()`](https://avi-kenny.github.io/SimEngine/reference/set_script.md)
  is called are available in all modes. See
  <https://github.com/Avi-Kenny/SimEngine/issues/99>.
- Expanded the documentation on updating and subsetting simulations,
  both locally (Advanced functionality vignette) and on a cluster
  (Parallelization vignette). See
  <https://github.com/Avi-Kenny/SimEngine/issues/88>.
- Fixed the `keep_errors=FALSE` option of
  [`update_sim()`](https://avi-kenny.github.io/SimEngine/reference/update_sim.md)
  and
  [`update_sim_on_cluster()`](https://avi-kenny.github.io/SimEngine/reference/update_sim_on_cluster.md),
  which previously had no effect; replicates that had errors are now
  rerun.
- Fixed a bug in which level values or replicates that were removed and
  later added back (via
  [`set_levels()`](https://avi-kenny.github.io/SimEngine/reference/set_levels.md)
  or
  [`set_config()`](https://avi-kenny.github.io/SimEngine/reference/set_config.md))
  were never run, both before and after the initial call to
  [`run()`](https://avi-kenny.github.io/SimEngine/reference/run.md).
- Simulations now behave more consistently when run serially, in
  parallel locally, and on a cluster:
  - Results, errors, and warnings are always sorted by `level_id` and
    `rep_id`, including after an update.
  - When running in parallel locally, packages attached in the current
    session, options set via
    [`options()`](https://rdrr.io/r/base/options.html), and S4 methods
    are now available to the simulation script.
  - On a cluster, objects created or changed after
    [`set_script()`](https://avi-kenny.github.io/SimEngine/reference/set_script.md)
    is called are now available to the simulation script, and
    [`update_sim_on_cluster()`](https://avi-kenny.github.io/SimEngine/reference/update_sim_on_cluster.md)
    uses the current versions of functions and objects, rather than
    those stored when the simulation was first run.
  - A simulation object that is loaded from a file, or created before
    another simulation object, can now be run or updated correctly if it
    is run in parallel or uses
    [`batch()`](https://avi-kenny.github.io/SimEngine/reference/batch.md)
    or
    [`use_method()`](https://avi-kenny.github.io/SimEngine/reference/use_method.md).
    Packages specified via
    [`set_config()`](https://avi-kenny.github.io/SimEngine/reference/set_config.md)
    are loaded if needed.
  - If an update removes all replicates that had errors, `sim$errors`
    and the run state are now updated accordingly when running locally.
  - Specifying `keep_errors=FALSE` in a call to
    [`update_sim()`](https://avi-kenny.github.io/SimEngine/reference/update_sim.md)
    on a cluster (rather than in
    [`update_sim_on_cluster()`](https://avi-kenny.github.io/SimEngine/reference/update_sim_on_cluster.md))
    now results in an error.

## SimEngine 1.3.0

CRAN release: 2023-10-26

#### Major changes

- Added an option for the
  [`summarize()`](https://avi-kenny.github.io/SimEngine/reference/summarize.md)
  function to calculate Monte Carlo standard errors and confidence
  intervals for all inferential summary statistics. For summary
  statistics meant to estimate a population quantity (e.g., the bias of
  an estimator), the Monte Carlo standard error quantifies variability
  due to running a finite number of simulation replicates.

#### Minor changes

- Fixed a bug associated with function scoping; see
  <https://github.com/Avi-Kenny/SimEngine/issues/92>.

## SimEngine 1.2.0

CRAN release: 2023-02-27

#### Major changes

- Added the
  [`batch()`](https://avi-kenny.github.io/SimEngine/reference/batch.md)
  function, which allows for sharing of data or objects between
  simulation replicates. Essentially, it allows you to take your
  simulation replicates and divide them into “batches”; all replicates
  in a given batch will then share a single set of objects. The most
  common use case for this is if you have a simulation that involves
  generating one dataset, analyzing it using multiple methods, and then
  repeating this a number of times. See the documentation for more info.
- Overhauled and simplified the interface of the
  [`summarize()`](https://avi-kenny.github.io/SimEngine/reference/summarize.md)
  function and added several summary metrics (correlation, covariance,
  n_reps); see the documentation for more info.
- Users can now run multiple simulation replicates per core when running
  code on a CCS using
  [`run_on_cluster()`](https://avi-kenny.github.io/SimEngine/reference/run_on_cluster.md).

#### Minor changes

- Added results of a call to
  [`sessionInfo()`](https://rdrr.io/r/utils/sessionInfo.html) to
  [`vars()`](https://avi-kenny.github.io/SimEngine/reference/vars.md).
- Changed `sim_id` to `rep_id` to avoid confusion with `sim_uid`.
- Removed the option for a user to specify a subset of `sim_uids`.
- Removed the `keep_extra` option from
  [`update_sim()`](https://avi-kenny.github.io/SimEngine/reference/update_sim.md)
  and
  [`update_sim_on_cluster()`](https://avi-kenny.github.io/SimEngine/reference/update_sim_on_cluster.md).
- Removed the `.add` option from
  [`set_levels()`](https://avi-kenny.github.io/SimEngine/reference/set_levels.md).
- Added a constraint to
  [`set_levels()`](https://avi-kenny.github.io/SimEngine/reference/set_levels.md)
  to prevent changing of level variables once they are initially set.
- Fixed a bug associated with functions that have a NULL environment
  (e.g. as.integer).
- Fixed bugs that previously prevented users from running a simulation
  with no levels.
- Various minor bug fixes.

## SimEngine 1.1.0

CRAN release: 2022-04-27

#### Major changes

- Removed the add\_\* functions, as we ultimately deemed these
  unnecessary to the workflow: `add_creator()`, `add_method()`,
  `add_constants()`. Instead, functions declared in the parent frame of
  the
  [`new_sim()`](https://avi-kenny.github.io/SimEngine/reference/new_sim.md)
  call are automatically added to the simulation object. It is now
  recommended that simulation constants are stored and referenced in the
  same way as levels; see “Advanced Usage” on the SimEngine website
  (<https://avi-kenny.github.io/SimEngine/>).

#### Minor changes

- Fixed a bug related to the use of closures added via `add_method()`.
- Added more info in the documentation about how to properly load
  packages via
  [`set_config()`](https://avi-kenny.github.io/SimEngine/reference/set_config.md)
  (since this was a source of confusion among some users).
- Fixed a few minor issues with the documentation.

## SimEngine 1.0.0

CRAN release: 2021-09-27

#### Major changes

- Initial package release

#### Minor changes

- None

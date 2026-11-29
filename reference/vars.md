# Access internal simulation variables

This is a "getter function" that returns the value of an internal
simulation variable. Do not change any of these variables manually.

## Usage

``` r
vars(sim, var)
```

## Arguments

- sim:

  A simulation object of class `sim_obj`, usually created by
  [`new_sim`](https://avi-kenny.github.io/SimEngine/reference/new_sim.md)

- var:

  If this argument is omitted, `vars` will return a list containing all
  available internal variables. If this argument is provided, it should
  equal one of the following character strings:

  - `seed`: the simulation seed; see
    [`set_config`](https://avi-kenny.github.io/SimEngine/reference/set_config.md)
    for more info on seeds.

  - `env`: a reference to the environment in which individual simulation
    replicates are run (advanced)

  - `num_sim_total`: The total number of simulation replicates for the
    simulation. This is particularly useful when a simulation is being
    run in parallel on a cluster computing system as a job array and the
    user needs to know the range of task IDs.

  - `run_state`: A character string describing the "run state" of the
    simulation. This will equal one of the following: "pre run" (the
    simulation has not yet been run), "run, no errors" (the simulation
    ran and had no errors), "run, some errors" (the simulation ran and
    had some errors), "run, all errors" (the simulation ran and all
    replicates had errors).

  - `session_info`: The results of a call to utils::sessionInfo() that
    occures when
    [new_sim](https://avi-kenny.github.io/SimEngine/reference/new_sim.md)
    is called.

  - `start_time`: The time at which the simulation started running. When
    running on a cluster computing system, this is the time at which the
    `first` block started. If the simulation is updated (via
    [`update_sim`](https://avi-kenny.github.io/SimEngine/reference/update_sim.md)
    or
    [`update_sim_on_cluster`](https://avi-kenny.github.io/SimEngine/reference/update_sim_on_cluster.md)),
    this remains the start time of the original run.

  - `end_time`: The time at which the simulation finished running. When
    running on a cluster computing system, this is the time at which the
    results were compiled in the `last` block (before the `last` code is
    run). If the simulation is updated, this is the time at which the
    most recent update finished.

  - `total_runtime`: The total runtime of the simulation, in seconds.
    When running on a cluster computing system, this is the time between
    the start of the `first` block and the end of the compilation of
    results in the `last` block (so it includes any time that jobs spent
    waiting in the queue). If the simulation is updated, the runtime of
    each update is added to this value; since time between runs is
    excluded, this may be less than the difference between `end_time`
    and `start_time`.

## Value

The value of the internal variable.

## Examples

``` r
sim <- new_sim()
sim %<>% set_levels(n = c(10, 100, 1000))
sim %<>% set_config(num_sim=10)
print(vars(sim, "seed"))
print(vars(sim, "env"))
print(vars(sim, "num_sim_total"))
```

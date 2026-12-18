# Hold a window at the least grid congestion it can be left with

The order of `minimize_grid_congestion = "peak"` at a grid capacity the
window cannot meet, as a sequence of LPs on the flexible power `x`:

## Usage

``` r
optimization_least_congestion(
  A,
  lhs,
  rhs,
  lower,
  upper,
  net0,
  import_capacity,
  export_capacity,
  import_slack,
  export_slack,
  energy = NULL
)
```

## Arguments

- A, lhs, rhs:

  matrix and numeric vectors, the constraints on `x`

- lower, upper:

  numeric vectors, the box of `x`

- net0:

  numeric vector, net flow without `x` (kW)

- import_capacity, export_capacity:

  numeric vectors, capacities of the net flow `net0 + x` and of its
  opposite

- import_slack, export_slack:

  numeric vectors, how far each slot may miss them (see
  [`optimization_slack_ceiling()`](https://resourcefully-dev.github.io/flextools/reference/optimization_slack_ceiling.md))

- energy:

  numeric vector or `NULL`, the energy each unit of `x` carries, when
  the window may carry less than all of it

## Value

list with the new `lower`, `upper`, `lhs` and `rhs`, and `energy`, the
least energy to carry (`NULL` without `energy`). `NULL` when no slot may
miss its capacity or an LP has no solution.

## Details

1.  the least congestion volume, the sum over the slots of the net flow
    above the capacity;

2.  of those schedules, the lowest highest step, one per direction;

3.  of those, with `energy`, the most energy.

It returns the bounds on `x` that only such schedules satisfy, and the
caller solves its own objective within them. Nothing is priced, so no
weight has to dominate the objective whatever its prices, the window's
length or the number of slots at the highest step, and the final problem
has no variable or row more than without congestion.

The schedules of least volume are described with the duals `y` of the
first LP (complementary slackness: every optimum meets with equality
each bound and row whose dual is not 0). With `s` the congestion of a
slot, a price of 1 and the row `x - s <= limit`, the dual is between 0
and 1: below 1, `s` is 0 in every optimum and the capacity is hard;
above 0, the row is tight, so the net flow is at the capacity or above
it.

Only the slots with a slack above 0 may miss their capacity. `lower` and
`upper` must keep the others within theirs, and admit `capacity + slack`
in these.

# Rows of the peak term on grid-capacity slack

A linear slack penalty prices every kW and slot missed alike, so among
the schedules that miss a capacity by the same volume the solver is
indifferent to how high the miss is in any one slot: with flat prices it
may leave the battery idle at the window's highest step and shave lower
ones instead. The epigraph term `z >= s_t` for every slot `t` that may
miss the capacity, with `z` priced, makes the highest miss cost on its
own, so the solver lowers it first, water-filling the miss across the
slots that have one. It adds one variable and one row per such slot, and
keeps the problem linear.

## Usage

``` r
optimization_peak_rows(slack_idx, slack_max, nv)
```

## Arguments

- slack_idx:

  list of integer vectors, the slack columns of each direction, one per
  slot of the window

- slack_max:

  list of numeric vectors, the slack's ceiling in each slot (see
  [`optimization_slack_ceiling()`](https://resourcefully-dev.github.io/flextools/reference/optimization_slack_ceiling.md));
  slots at 0 cannot miss and get no row

- nv:

  integer, number of variables before the `z` columns

## Value

list: `n`, the number of `z` columns (appended after `nv`); `ub`, their
upper bounds; `A`, the rows `s_t - z <= 0` (a sparse matrix of `nv + n`
columns, `NULL` when `n` is 0)

## Details

One `z` per direction (import, export) with any slot that may miss it.

# Cumulative headroom of the V2G sessions arrived by each slot

Cumulative headroom of the V2G sessions arrived by each slot

## Usage

``` r
v2g_headroom_cumsum(sessions, headroom, dttm_seq)
```

## Arguments

- sessions:

  tibble of sessions

- headroom:

  numeric vector, kWh per session (see
  [`v2g_headroom()`](https://resourcefully-dev.github.io/flextools/reference/v2g_headroom.md))

- dttm_seq:

  datetime vector of the window

## Value

numeric vector of `length(dttm_seq)`, in the units of the setpoint (kW
per slot, i.e. kWh divided by the slot length in hours)

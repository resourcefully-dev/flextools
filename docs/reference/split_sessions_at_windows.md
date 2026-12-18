# Split sessions at the optimization window boundaries

A session whose connection crosses a window boundary is cut into one
part per window: each part keeps the session's `Session` id, `Power`,
`Profile` and `Timecycle`, gets the real connection interval of its
window, a `Part` number, and a share of the energy proportional to its
connection time. Sessions that cross no boundary are returned unchanged
with `Part = 1`.

## Usage

``` r
split_sessions_at_windows(
  sessions,
  boundaries,
  time_resolution,
  charging_power_min = 0
)
```

## Arguments

- sessions:

  tibble, sessions as returned by
  [`evsim::adapt_charging_features()`](https://resourcefully-dev.github.io/evsim/reference/adapt_charging_features.html)

- boundaries:

  POSIXct vector, window start instants (and the end of the last
  window); only boundaries strictly inside a connection split it

- time_resolution:

  numeric, minutes

- charging_power_min:

  numeric, minimum charging power in kW (default 0). Sessions below it
  are split as uncontrolled.

## Value

the sessions tibble with a `Part` column, possibly more rows

## Details

The share is by connection time, not by what nominal charging would
deliver first: a car that arrives 45 minutes before a boundary and stays
nine hours would otherwise carry most of its energy into those 45
minutes, where no capacity could hold it and the `energy_min` floor
would force it through. Proportional puts the energy where the
flexibility is. The parts sum to the session's energy up to the
2-decimal rounding of each part.

A part that could not fill one time slot at nominal power (energy below
`Power * time_resolution / 60`) is folded into its longest neighbouring
part instead of being emitted:
[`evsim::get_demand()`](https://resourcefully-dev.github.io/evsim/reference/get_demand.html)
renders sub-slot charging as a whole slot at nominal power, so such a
part would enter the optimizer as several times its real energy. Folding
keeps the energy and drops the sliver of connection time, which is what
the scheduler could do with it anyway. A session that arrives shortly
before a boundary and stays long therefore moves whole into the next
window. The charging features of every part are recomputed with
[`evsim::adapt_charging_features()`](https://resourcefully-dev.github.io/evsim/reference/adapt_charging_features.html).

A session whose nominal `Power` is below `charging_power_min` is never
responsive and charges as uncontrolled, so its parts follow that charge
instead: each part gets what nominal charging from arrival delivers in
its window, and none is folded. Proportional shares would move energy
past the boundary that the uncontrolled charge never had there: a 3.7 kW
session of 22 kWh from 17:00 to 07:00 split at 06:00 would charge 1.57
kWh at 06:00 instead of finishing at 22:57.

# Sessions back in battery-side energy, with their losses

The inverse of
[`sessions_to_grid_side()`](https://resourcefully-dev.github.io/flextools/reference/sessions_to_grid_side.md)
on the returned session rows. A row's grid-side `Energy` (its `Power`
over its `ChargingHours`) becomes what its battery gained:
`Energy * Efficiency` while charging, and `Energy / Efficiency` (more
negative) while discharging. `EnergyToCharge`, what was left to charge,
is scaled back by `Efficiency`. Two columns carry the losses of each row
in kWh, both at or above 0:

## Usage

``` r
sessions_to_battery_side(sessions, digits)
```

## Arguments

- sessions:

  tibble of session rows with a valid `Efficiency` column

- digits:

  integer, decimals of the converted columns

## Value

`sessions`, with `Energy` and `EnergyToCharge` battery-side and the
`ChargingLosses` and `DischargeLosses` columns

## Details

- `ChargingLosses`: grid-side energy charged minus what reached the
  battery, `Energy_grid * (1 - Efficiency)`.

- `DischargeLosses`: what left the battery minus the grid-side energy
  discharged, `|Energy_grid| * (1 / Efficiency - 1)`.

So a row's grid-side energy is
`Energy + ChargingLosses + DischargeLosses`, as
[`get_conversion_losses()`](https://resourcefully-dev.github.io/flextools/reference/get_conversion_losses.md)
adds them to the storage-side power. A row at `Efficiency = 1` keeps its
values untouched and has no losses.

# Validate the `BatteryCapacity` column of the V2G sessions

Validate the `BatteryCapacity` column of the V2G sessions

## Usage

``` r
check_battery_capacity(sessions)
```

## Arguments

- sessions:

  tibble of sessions with a `BatteryCapacity` column

## Value

`TRUE`, invisibly. Stops naming the sessions whose capacity is not a
positive finite number.

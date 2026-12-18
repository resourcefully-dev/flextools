# Validate the `Efficiency` column of the sessions

Shared by
[`smart_charging()`](https://resourcefully-dev.github.io/flextools/reference/smart_charging.md),
[`schedule_sessions()`](https://resourcefully-dev.github.io/flextools/reference/schedule_sessions.md)
and
[`smart_v2g()`](https://resourcefully-dev.github.io/flextools/reference/smart_v2g.md).
The column is optional: without it every session is lossless.

## Usage

``` r
check_sessions_efficiency(sessions)
```

## Arguments

- sessions:

  tibble of sessions

## Value

`TRUE`, invisibly, when the sessions carry a valid `Efficiency` column,
`FALSE` when they carry none. Stops naming the sessions whose efficiency
is NA or outside (0, 1\].

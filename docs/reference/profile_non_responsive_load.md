# Load of a profile's non-responsive sessions

Load of a profile's non-responsive sessions

## Usage

``` r
profile_non_responsive_load(sessions_window, profile, dttm_seq)
```

## Arguments

- sessions_window:

  tibble, the sessions of the window, with `Responsive`.

- profile:

  character, the user profile.

- dttm_seq:

  datetime vector of the window.

## Value

numeric vector, kW per slot (0 without such sessions).

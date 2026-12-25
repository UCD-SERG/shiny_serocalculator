# Server Logic for Seroincidence Estimation

Server Logic for Seroincidence Estimation

## Usage

``` r
estimate_seroincidence_server(
  id,
  pop_data,
  curve_data,
  noise_data,
  imported_data
)
```

## Arguments

- id:

  A string to identify a namespace

- pop_data:

  Reactive expression for population data

- curve_data:

  Reactive expression for curve data

- noise_data:

  Reactive expression for noise data

- imported_data:

  data returned by import_data_module

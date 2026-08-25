# Tomato Nitrogen Fertilization RCBD Dataset

A randomized complete block design (RCBD / DBCA) testing 4 nitrogen
fertilizer levels with 5 field blocks, containing intentional missing
units for unbalance testing.

## Usage

``` r
data(tomato_rcbd)
```

## Format

A data frame with 20 rows and 4 variables.

## Details

- `block`: Field block (Block_1 to Block_5).

- `treatment`: Nitrogen level (N0_Control, N50, N100, N150).

- `fruit_weight`: Commercial fruit yield per plot (kg).

- `plant_density`: Count of established plants per plot (covariate).

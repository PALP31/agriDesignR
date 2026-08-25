# Fungicide Dose-Response Spore Count CRD Dataset

A completely randomized design (CRD / DCA) evaluating fungal spore
germination counts across 6 fungicide doses with 6 replications.

## Usage

``` r
data(fungicide_crd)
```

## Format

A data frame with 36 rows and 3 variables.

## Details

- `dose`: Fungicide concentration (Dose_0 to Dose_5).

- `rep`: Replicate index (1 to 6).

- `spore_count`: Observed viable spore count (discrete count).

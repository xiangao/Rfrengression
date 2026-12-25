# Reset Outcome Models

If we want to start over we draw new weights for model_y and model_eta.
We also clear any causal margin we supplied.

## Usage

``` r
reset_y_models(model, ...)

# S3 method for class 'frengression'
reset_y_models(model, ...)
```

## Arguments

- model:

  A frengression object.

- ...:

  Additional arguments (ignored).

## Value

The model with reinitialized outcome networks.

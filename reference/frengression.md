# Create a Frengression Model

Suppose we would like to change the effect of X on Y in a simulation but
keep the same association between X and Z. In a cross section we can use
frengression to do this. We split P(X, Y, Z) into three parts and fit
one network for each. We have P(X,Z), the causal margin P(Y\|do(X)) and
the remaining association eta(X,Z).

## Usage

``` r
frengression(
  x_dim,
  y_dim,
  z_dim,
  num_layer = 3,
  hidden_dim = 100,
  noise_dim = 10,
  x_binary = FALSE,
  z_binary_dims = 0,
  y_binary = FALSE
)
```

## Arguments

- x_dim:

  Dimension of treatment variable X.

- y_dim:

  Dimension of outcome variable Y.

- z_dim:

  Dimension of confounder variable Z.

- num_layer:

  Number of layers in each sub-network (default: 3).

- hidden_dim:

  Hidden layer width (default: 100).

- noise_dim:

  Noise dimension for stochastic generation (default: 10).

- x_binary:

  Logical; is X binary? (default: FALSE).

- z_binary_dims:

  Number of leading Z dimensions that are binary (default: 0).

- y_binary:

  Logical; is Y binary? (default: FALSE).

## Value

Where are the three fits? We keep the networks and the parameters
together in an S3 object of class frengression.

## Examples

``` r
# \donttest{
  model <- frengression(x_dim = 1, y_dim = 1, z_dim = 1)
#> Error: Lantern is not loaded. Please use `install_torch()` to install additional dependencies.
# }
```

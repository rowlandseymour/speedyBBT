# Plot Quality Parameter Posteriors

Generates a plot of the posterior mean and 95% credible interval of the
quality parameter estimates.

## Usage

``` r
plot_qualities(
  model_output,
  item_names,
  flip = FALSE,
  main = "Posterior Mean and 95% Credible \n Interval of Item Quality",
  xlab = "Item",
  ylab = "Posterior Mean Quality",
  quality_label = NULL,
  ...
)
```

## Arguments

- model_output:

  The ["mcmc"](https://rdrr.io/pkg/coda/man/mcmc.html) model output
  object containing the draws.

- item_names:

  A character vector containing the names of the items (e.g., players or
  wards).

- flip:

  Whether to flip the plot to put the quality estimates on the x-axis
  instead of the y-axis; defaults to FALSE.

- main:

  The text to use for the plot title.

- xlab:

  The text to use for the x-axis label.

- ylab:

  The text to use for the y-axis label.

- quality_label:

  A vector of three custom labels to use instead of numbers on the
  quality axis.

- ...:

  other arguments passed to `plot`

## Value

A data frame of the plotted values, with columns:

- item:

  The item labels.

- mean:

  The posterior mean of the quality parameter estimates.

- lowerCI:

  The lower limit of the 95% credible interval.

- upperCI:

  The upper limit of the 95% credible interval.

Rows are labelled by the parameter name (e.g. `lambda[1]`) and in
ascending order of the posterior means.

## Examples

``` r

# Fit a Bradley_Terry model to the `wimbledon` data
wimbledonModel <- BBTm(
  outcome = wimbledon$matches$outcome,
  item2 = wimbledon$matches$loser,
  item1 = wimbledon$matches$winner,
  advantage = wimbledon$matches$secondWeek,
  formula = ~ rank + points,
  data = wimbledon$players,
  n.iter = 200
)

# Plot the posterior means of the player strengths, saving the plotted values
players <- wimbledon$players$name
p <- plot_qualities(model_output = wimbledonModel, item_names = players)

head(p)
#>                    item      mean   lowerCI    upperCI
#> lambda[5]       Stebe C -4.762177 -7.845028 -1.4902359
#> lambda[63]       Jubb P -3.858694 -6.298718 -1.2659745
#> lambda[79] Tipsarevic J -2.359362 -3.751878 -0.9011085
#> lambda[54]     Sugita Y -2.209226 -3.501318 -0.8580281
#> lambda[73]     Darcis S -1.646657 -2.551516 -0.7017176
#> lambda[18]  Arnaboldi A -1.624946 -2.515114 -0.6939383
```

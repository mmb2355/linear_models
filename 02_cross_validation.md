Cross Validation
================
2026-11-17

## libraries

## simulate data

``` r
nonlin_df =
  tibble(
    id = 1:100,
    x = runif(100, 0, 1),
    y = 1 - 10*(x - 0.3)^2 + rnorm(100, 0, 1)
  )
```

### look at the data

``` r
nonlin_df |> 
  ggplot(aes(x = x, y = y)) +
  geom_point()
```

![](02_cross_validation_files/figure-gfm/unnamed-chunk-3-1.png)<!-- -->

## cross validation – by hand

### get training and testing datasets

``` r
train_df = sample_n(nonlin_df, size = 80)
test_df = anti_join(nonlin_df, train_df, by = "id")
```

- anti_join: joins dfs that do not share the same obs

### fit three models

``` r
linear_mod = lm(y ~ x, data = train_df)
smooth_mod = gam(y ~ s(x), data = train_df)
wiggly_mod = gam(y ~ s(x, k = 30), sp = 10e-6, data = train_df)
```

### can i see what i just did…

``` r
train_df |> 
  add_predictions(linear_mod) |> 
  ggplot(aes(x = x, y =y)) +
  geom_point() +
  geom_line(aes(y = pred), color = "red")
```

![](02_cross_validation_files/figure-gfm/unnamed-chunk-6-1.png)<!-- -->

``` r
train_df |> 
  add_predictions(smooth_mod) |> 
  ggplot(aes(x = x, y =y)) +
  geom_point() +
  geom_line(aes(y = pred), color = "red")
```

![](02_cross_validation_files/figure-gfm/unnamed-chunk-6-2.png)<!-- -->

``` r
train_df |> 
  add_predictions(wiggly_mod) |> 
  ggplot(aes(x = x, y =y)) +
  geom_point() +
  geom_line(aes(y = pred), color = "red")
```

![](02_cross_validation_files/figure-gfm/unnamed-chunk-6-3.png)<!-- -->

- smooth_mod does the best in accuracy…linear_mod does not capture most
  of the data points and wiggly_mod chases the data points too much

``` r
train_df |> 
  gather_predictions(linear_mod, smooth_mod, wiggly_mod) |> 
  ggplot(aes(x = x, y =y)) +
  geom_point() +
  geom_line(aes(y = pred), color = "red") +
  facet_grid(. ~ model)
```

![](02_cross_validation_files/figure-gfm/unnamed-chunk-7-1.png)<!-- -->

### look at prediction accuracy

``` r
rmse(linear_mod, test_df)
```

    ## [1] 0.9574374

``` r
rmse(smooth_mod, test_df)
```

    ## [1] 0.7831316

``` r
rmse(wiggly_mod, test_df)
```

    ## [1] 0.9625644

- rmse: root mean standard error
- smooth_mod made best prediction b/c it is the smallest value

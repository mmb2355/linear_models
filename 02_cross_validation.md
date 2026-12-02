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
  ggplot(aes(x = x, y = y)) +
  geom_point() +
  geom_line(aes(y = pred), color = "red")
```

![](02_cross_validation_files/figure-gfm/unnamed-chunk-6-1.png)<!-- -->

``` r
train_df |> 
  add_predictions(smooth_mod) |> 
  ggplot(aes(x = x, y = y)) +
  geom_point() +
  geom_line(aes(y = pred), color = "red")
```

![](02_cross_validation_files/figure-gfm/unnamed-chunk-6-2.png)<!-- -->

``` r
train_df |> 
  add_predictions(wiggly_mod) |> 
  ggplot(aes(x = x, y = y)) +
  geom_point() +
  geom_line(aes(y = pred), color = "red")
```

![](02_cross_validation_files/figure-gfm/unnamed-chunk-6-3.png)<!-- -->

- smooth_mod does the best in accuracy…linear_mod does not capture most
  of the data points and wiggly_mod chases the data points too much

``` r
train_df |> 
  gather_predictions(linear_mod, smooth_mod, wiggly_mod) |> 
  ggplot(aes(x = x, y = y)) +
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

## cross validation using `modelr`

``` r
cv_df =
  crossv_mc(nonlin_df, 100)
```

### what is happening here?

``` r
cv_df |> pull(train) |> nth(1) |> as_tibble()
```

    ## # A tibble: 79 × 3
    ##       id      x      y
    ##    <int>  <dbl>  <dbl>
    ##  1     1 0.266   1.39 
    ##  2     2 0.372   0.336
    ##  3     3 0.573   0.597
    ##  4     4 0.908  -3.83 
    ##  5     6 0.898  -0.600
    ##  6     7 0.945  -3.52 
    ##  7     8 0.661  -1.35 
    ##  8     9 0.629   0.487
    ##  9    10 0.0618  0.297
    ## 10    11 0.206   3.31 
    ## # ℹ 69 more rows

``` r
cv_df |> pull(test) |> nth(1) |> as_tibble()
```

    ## # A tibble: 21 × 3
    ##       id      x       y
    ##    <int>  <dbl>   <dbl>
    ##  1     5 0.202   2.34  
    ##  2    12 0.177   0.808 
    ##  3    19 0.380   1.09  
    ##  4    22 0.212   0.213 
    ##  5    28 0.382   0.933 
    ##  6    31 0.482   0.0998
    ##  7    37 0.794  -0.380 
    ##  8    42 0.647   1.00  
    ##  9    47 0.0233 -1.04  
    ## 10    56 0.0995  2.37  
    ## # ℹ 11 more rows

- nth(): looks at nth number of the list created (here it is a resample)

``` r
cv_df =
  cv_df |> 
  mutate(
    train = map(train, as_tibble),
    test = map(test, as_tibble)
  )
```

### fit models and get rmse’s for them

``` r
cv_df = 
  cv_df |> 
  mutate(
    linear_mod = map(.x = train, ~lm(y ~ x, data = .x)),
    smooth_mod = map(.x = train, ~gam(y ~ s(x), data = .x)),
    wiggly_mod = map(.x = train, ~gam(y ~ s(x, k = 30), sp = 10e-6, data = .x))
  ) |> 
  mutate(
    rmse_linear = map2_dbl(.x = linear_mod, .y = test, ~rmse(model = .x, data = .y)),
    rmse_smooth = map2_dbl(.x = smooth_mod, .y = test, ~rmse(model = .x, data = .y)),
    rmse_wiggly = map2_dbl(.x = wiggly_mod, .y = test, ~rmse(model = .x, data = .y))
  )
```

- map2: other map
- map_dbl: gives actual value

### what do these results say about the model choices?

``` r
cv_df |> 
  select(starts_with("rmse")) |> 
  pivot_longer(
    everything(),
    names_to = "model",
    values_to = "rmse",
    names_prefix = "rmse_"
  ) |> 
  ggplot(aes(x = model, y = rmse)) +
  geom_violin()
```

![](02_cross_validation_files/figure-gfm/unnamed-chunk-13-1.png)<!-- -->

### compute averages

``` r
cv_df |> 
  select(starts_with("rmse")) |> 
  pivot_longer(
    everything(),
    names_to = "model",
    values_to = "rmse",
    names_prefix = "rmse_"
  ) |> 
  group_by(model) |> 
  summarize(avg_rmse = mean(rmse))
```

    ## # A tibble: 3 × 2
    ##   model  avg_rmse
    ##   <chr>     <dbl>
    ## 1 linear    1.14 
    ## 2 smooth    0.950
    ## 3 wiggly    1.18

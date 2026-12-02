Bootstrapping
================
2026-11-19

## simulate data

``` r
n_samp = 250

sim_df_const = 
  tibble(
    x = rnorm(n_samp, 1, 1),
    error = rnorm(n_samp, 0, 1),
    y = 2 + 3 * x + error
  )

sim_df_nonconst = sim_df_const |> 
  mutate(
  error = error * .75 * x,
  y = 2 + 3 * x + error
)
```

### plot datasets

``` r
sim_df_const |> 
  ggplot(aes(x = x, y = y)) +
  geom_point() +
  geom_smooth(method = "lm")
```

    ## `geom_smooth()` using formula = 'y ~ x'

![](03_bootstrapping_files/figure-gfm/unnamed-chunk-3-1.png)<!-- -->

``` r
sim_df_nonconst |> 
  ggplot(aes(x = x, y = y)) +
  geom_point() +
  geom_smooth(method = "lm")
```

    ## `geom_smooth()` using formula = 'y ~ x'

![](03_bootstrapping_files/figure-gfm/unnamed-chunk-3-2.png)<!-- -->

- in the sim_df_nonconst, there is a lot of uncertainty in the plot near
  the ends, violates linear regression rules…why we need a bootstrap

``` r
lm(y ~ x, data = sim_df_const) |> broom::tidy()
```

    ## # A tibble: 2 × 5
    ##   term        estimate std.error statistic   p.value
    ##   <chr>          <dbl>     <dbl>     <dbl>     <dbl>
    ## 1 (Intercept)     1.98    0.0981      20.2 3.65e- 54
    ## 2 x               3.04    0.0699      43.5 3.84e-118

``` r
lm(y ~ x, data = sim_df_nonconst) |> broom::tidy()
```

    ## # A tibble: 2 × 5
    ##   term        estimate std.error statistic   p.value
    ##   <chr>          <dbl>     <dbl>     <dbl>     <dbl>
    ## 1 (Intercept)     1.93    0.105       18.5 1.88e- 48
    ## 2 x               3.11    0.0747      41.7 5.76e-114

## draw one bootstrap sample

``` r
boot_sample = function(df){
  
  sample_frac(df, replace = TRUE) |> 
    arrange(x)
  
}
```

### check if this works

``` r
boot_sample(sim_df_nonconst) |> 
  ggplot(aes(x = x, y = y)) +
  geom_point(alpha = 0.3) +
  geom_smooth(method = "lm") +
  ylim(-5, 16)
```

    ## `geom_smooth()` using formula = 'y ~ x'

![](03_bootstrapping_files/figure-gfm/unnamed-chunk-6-1.png)<!-- -->

- sample_frac(): draws sample of proportion of dataset

``` r
boot_sample(sim_df_nonconst) |> 
  lm(y ~ x, data = _) |> 
  broom::tidy()
```

    ## # A tibble: 2 × 5
    ##   term        estimate std.error statistic   p.value
    ##   <chr>          <dbl>     <dbl>     <dbl>     <dbl>
    ## 1 (Intercept)     1.90    0.0982      19.3 2.45e- 51
    ## 2 x               3.14    0.0688      45.6 1.18e-122

## many samples and analysis

``` r
boot_straps =
  tibble(
    strap_number = 1:1000,
    strap_sample = rerun(1000, boot_sample(sim_df_nonconst))
  )
```

    ## Warning: `rerun()` was deprecated in purrr 1.0.0.
    ## ℹ Please use `map()` instead.
    ##   # Previously
    ##   rerun(1000, boot_sample(sim_df_nonconst))
    ## 
    ##   # Now
    ##   map(1:1000, ~ boot_sample(sim_df_nonconst))
    ## This warning is displayed once per session.
    ## Call `lifecycle::last_lifecycle_warnings()` to see where this warning was
    ## generated.

### can i run my analysis on these? yes

``` r
boot_results = 
  boot_straps |> 
  mutate(
    models = map(.x = strap_sample, ~lm(y ~ x, data = .x)),
    results = map(models, broom::tidy)
  ) |> 
  select(strap_number, results) |> 
  unnest(results)
```

### what do i have now?

``` r
boot_results |> 
  group_by(term) |> 
  summarize(
    mean_est = mean(estimate),
    sd_est = sd(estimate)
  )
```

    ## # A tibble: 2 × 3
    ##   term        mean_est sd_est
    ##   <chr>          <dbl>  <dbl>
    ## 1 (Intercept)     1.93 0.0748
    ## 2 x               3.11 0.101

``` r
lm(y ~ x, data = sim_df_nonconst) |> broom::tidy()
```

    ## # A tibble: 2 × 5
    ##   term        estimate std.error statistic   p.value
    ##   <chr>          <dbl>     <dbl>     <dbl>     <dbl>
    ## 1 (Intercept)     1.93    0.105       18.5 1.88e- 48
    ## 2 x               3.11    0.0747      41.7 5.76e-114

- the variance (sd) using bootstrap is smaller than the original
  lm…which is what it is supposed to do

### look at distributions

``` r
boot_results |> 
  filter(term == "x") |> 
  ggplot(aes(x = estimate)) +
  geom_density()
```

![](03_bootstrapping_files/figure-gfm/unnamed-chunk-11-1.png)<!-- -->

### construct bootstrap CI

``` r
boot_results |> 
  group_by(term) |> 
  summarize(
    ci_lower = quantile(estimate, 0.025),
    ci_upper = quantile(estimate, 0.975)
  )
```

    ## # A tibble: 2 × 3
    ##   term        ci_lower ci_upper
    ##   <chr>          <dbl>    <dbl>
    ## 1 (Intercept)     1.79     2.08
    ## 2 x               2.91     3.31

## bootstrap using `modelr`

``` r
boot_straps = 
  sim_df_nonconst |> 
  modelr::bootstrap(n = 1000)

boot_straps |> pull(strap) |> nth(1) |> as_tibble()
```

    ## # A tibble: 250 × 3
    ##         x  error     y
    ##     <dbl>  <dbl> <dbl>
    ##  1  2.52   0.528 10.1 
    ##  2  2.06   1.74   9.91
    ##  3  2.18   1.00   9.53
    ##  4  2.47  -0.224  9.17
    ##  5 -0.989 -1.97  -2.93
    ##  6  0.431 -0.106  3.19
    ##  7  0.666  0.285  4.28
    ##  8  0.793 -0.101  4.28
    ##  9  0.348 -0.497  2.55
    ## 10  1.98   0.745  8.70
    ## # ℹ 240 more rows

### can we simplify anything? yes

``` r
sim_df_nonconst |> 
  modelr::bootstrap(n = 1000) |> 
  mutate(
    models = map(strap, \(df) lm(y ~ x, data = df) ),
    results = map(models, broom::tidy)) |> 
  select(-strap, -models) |> 
  unnest(results) |> 
  group_by(term) |> 
  summarize(boot_se = sd(estimate))
```

    ## # A tibble: 2 × 2
    ##   term        boot_se
    ##   <chr>         <dbl>
    ## 1 (Intercept)  0.0793
    ## 2 x            0.104

## revist nyc airbnb

``` r
data("nyc_airbnb")

nyc_airbnb = 
  nyc_airbnb |> 
  mutate(stars = review_scores_location / 2) |> 
  rename(
    borough = neighbourhood_group,
    neighborhood = neighbourhood) |> 
  filter(borough != "Staten Island") |> 
  select(price, stars, borough, neighborhood, room_type)
```

``` r
nyc_airbnb |> 
  ggplot(aes(x = stars, y = price)) +
  geom_point()
```

    ## Warning: Removed 9962 rows containing missing values or values outside the scale range
    ## (`geom_point()`).

![](03_bootstrapping_files/figure-gfm/unnamed-chunk-16-1.png)<!-- -->

``` r
nyc_airbnb |> 
  filter(borough == "Manhattan") |> 
  drop_na(stars) |> 
  ggplot(aes(x = stars, y = price)) +
  geom_point()
```

![](03_bootstrapping_files/figure-gfm/unnamed-chunk-17-1.png)<!-- -->

``` r
nyc_airbnb |> 
  filter(borough == "Manhattan") |> 
  drop_na(stars) |> 
  modelr::bootstrap(n = 1000) |> 
  mutate(
    models = map(strap, \(df) lm(price ~ stars + room_type, data = df)),
    results = map(models, broom::tidy)) |> 
  select(results) |> 
  unnest(results) |> 
  filter(term == "stars") |> 
  ggplot(aes(x = estimate)) + geom_density()
```

![](03_bootstrapping_files/figure-gfm/unnamed-chunk-18-1.png)<!-- -->

### compare this to `lm`

``` r
nyc_airbnb |> 
  filter(borough == "Manhattan") |> 
  drop_na(stars) |> 
  lm(price ~ stars, data = _) |> 
  broom::tidy()
```

    ## # A tibble: 2 × 5
    ##   term        estimate std.error statistic  p.value
    ##   <chr>          <dbl>     <dbl>     <dbl>    <dbl>
    ## 1 (Intercept)    -34.3     22.9      -1.50 1.35e- 1
    ## 2 stars           43.3      4.78      9.07 1.39e-19

p8105_hw6_yw4854
================
Yuxuan Wang
2026-11-30

# problem 1

## data cleaning

``` r
homicide_df = 
  read_csv("data/homicide-data.csv", na = c("", "Unknown")) |>
  mutate(
    city_state = str_c(city, state, sep = ", "),
    resolved = if_else(disposition == "Closed by arrest", 1, 0),
    victim_age = as.numeric(victim_age)
  ) |>
  filter(
    !city_state %in% c("Dallas, TX", "Phoenix, AZ",
                       "Kansas City, MO", "Tulsa, AL"),
    victim_race %in% c("White", "Black")
  ) |>
  mutate(
    victim_sex = factor(victim_sex, levels = c("Female", "Male")),
    victim_race = factor(victim_race, levels = c("White", "Black"))
  ) |>
  drop_na(victim_age, victim_sex, victim_race, resolved)
```

    ## Rows: 52179 Columns: 12
    ## ── Column specification ────────────────────────────────────────────────────────
    ## Delimiter: ","
    ## chr (8): uid, victim_last, victim_first, victim_race, victim_sex, city, stat...
    ## dbl (4): reported_date, victim_age, lat, lon
    ## 
    ## ℹ Use `spec()` to retrieve the full column specification for this data.
    ## ℹ Specify the column types or set `show_col_types = FALSE` to quiet this message.

``` r
homicide_df
```

    ## # A tibble: 39,362 × 14
    ##    uid        reported_date victim_last  victim_first victim_race victim_age
    ##    <chr>              <dbl> <chr>        <chr>        <fct>            <dbl>
    ##  1 Alb-000003      20100601 SATTERFIELD  VIVIANA      White               15
    ##  2 Alb-000005      20100102 MULA         VIVIAN       White               72
    ##  3 Alb-000006      20100126 BOOK         GERALDINE    White               91
    ##  4 Alb-000009      20100130 MARTIN-LEYVA GUSTAVO      White               56
    ##  5 Alb-000016      20100308 GRAY         STEFANIA     White               43
    ##  6 Alb-000018      20100323 DAVID        LARRY        White               52
    ##  7 Alb-000019      20100402 BRITO        ELIZABETH    White               22
    ##  8 Alb-000021      20100423 KING         TEVION       Black               15
    ##  9 Alb-000022      20100423 BOYKIN       CEDRIC       Black               25
    ## 10 Alb-000023      20100518 BARRAGAN     MIGUEL       White               20
    ## # ℹ 39,352 more rows
    ## # ℹ 8 more variables: victim_sex <fct>, city <chr>, state <chr>, lat <dbl>,
    ## #   lon <dbl>, disposition <chr>, city_state <chr>, resolved <dbl>

``` r
homicide_df |>
  summarize(
    n_observations = n(),
    n_cities = n_distinct(city_state),
    missing_age = sum(is.na(victim_age))
  )
```

    ## # A tibble: 1 × 3
    ##   n_observations n_cities missing_age
    ##            <int>    <int>       <int>
    ## 1          39362       47           0

``` r
homicide_df |>
  count(victim_race, victim_sex)
```

    ## # A tibble: 4 × 3
    ##   victim_race victim_sex     n
    ##   <fct>       <fct>      <int>
    ## 1 White       Female      1818
    ## 2 White       Male        4453
    ## 3 Black       Female      4012
    ## 4 Black       Male       29079

``` r
homicide_df |>
  count(resolved)
```

    ## # A tibble: 2 × 2
    ##   resolved     n
    ##      <dbl> <int>
    ## 1        0 20155
    ## 2        1 19207

The homicide data were cleaned by combining city and state into a single
variable and creating a binary variable to indicate whether a homicide
was resolved. The four specified city-state combinations were excluded,
and the analysis was restricted to White and Black victims. Victim age
was converted to a numeric variable, and observations with missing
values in the regression variables were removed.

## Logistic Regression for Baltimore

``` r
baltimore_df = 
  homicide_df |>
  filter(city_state == "Baltimore, MD")
baltimore_model =
  glm(
    resolved ~ victim_age + victim_sex + victim_race,
    data = baltimore_df,
    family = binomial()
  )
baltimore_model
```

    ## 
    ## Call:  glm(formula = resolved ~ victim_age + victim_sex + victim_race, 
    ##     family = binomial(), data = baltimore_df)
    ## 
    ## Coefficients:
    ##      (Intercept)        victim_age    victim_sexMale  victim_raceBlack  
    ##         1.151737         -0.006727         -0.854463         -0.841756  
    ## 
    ## Degrees of Freedom: 2752 Total (i.e. Null);  2749 Residual
    ## Null Deviance:       3568 
    ## Residual Deviance: 3493  AIC: 3501

``` r
baltimore_or =
  baltimore_model |>
  broom::tidy(conf.int = TRUE, exponentiate = TRUE) |>
  filter(term == "victim_sexMale") |>
  select(term, estimate, conf.low, conf.high)

baltimore_or |>
  knitr::kable(digits = 3)
```

| term           | estimate | conf.low | conf.high |
|:---------------|---------:|---------:|----------:|
| victim_sexMale |    0.426 |    0.324 |     0.558 |

After adjusting for victim age and race, the odds of solving homicides
involving male victims in Baltimore were 57.4% lower than those
involving female victims (OR = 0.426, 95% CI: 0.324–0.558). Since the
confidence interval does not include 1, this association is
statistically significant.

## Logistic Regression for All Cities

``` r
city_or = 
  homicide_df |>
  nest(data = -city_state) |>
  mutate(
    models = map(
      data,
      \(df) glm(
        resolved ~ victim_age + victim_sex + victim_race,
        data = df,
        family = binomial()
      )
    ),
    results = map(
      models,
      \(model) broom::tidy(
        model,
        conf.int = TRUE,
        exponentiate = TRUE
      )
    )
  ) |>
  select(city_state, results) |>
  unnest(results) |>
  filter(term == "victim_sexMale") |>
  select(city_state, estimate, conf.low, conf.high) |>
  arrange(estimate)
city_or
```

    ## # A tibble: 47 × 4
    ##    city_state      estimate conf.low conf.high
    ##    <chr>              <dbl>    <dbl>     <dbl>
    ##  1 New York, NY       0.262    0.133     0.485
    ##  2 Baton Rouge, LA    0.381    0.204     0.684
    ##  3 Omaha, NE          0.382    0.199     0.711
    ##  4 Cincinnati, OH     0.400    0.231     0.667
    ##  5 Chicago, IL        0.410    0.336     0.501
    ##  6 Long Beach, CA     0.410    0.143     1.02 
    ##  7 San Diego, CA      0.413    0.191     0.830
    ##  8 Baltimore, MD      0.426    0.324     0.558
    ##  9 Pittsburgh, PA     0.431    0.263     0.696
    ## 10 Denver, CO         0.479    0.233     0.962
    ## # ℹ 37 more rows

## Visualization and Interpretation

``` r
city_or |>
  mutate(city_state = fct_reorder(city_state, estimate)) |>
  ggplot(aes(x = estimate, y = city_state)) +
  geom_pointrange(
    aes(xmin = conf.low, xmax = conf.high),
    color = "blue"
  ) +
  geom_vline(
    xintercept = 1,
    linetype = "dashed",
    color = "red"
  ) +
  labs(
    title = "Adjusted Odds Ratios of Homicide Resolution by City",
    subtitle = "Male vs. female victims, adjusted for age and race",
    x = "Adjusted Odds Ratio (95% CI)",
    y = "City"
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_text(size = 9),
    plot.title = element_text(face = "bold")
  )
```

![](Untitled_files/figure-gfm/unnamed-chunk-6-1.png)<!-- --> The plot
shows that the adjusted odds ratios vary across the 47 cities. Among
these cities, 41 have odds ratios below 1, and 22 show a statistically
significant difference, with lower odds of homicide resolution for male
victims after adjusting for age and race. New York has the lowest
adjusted odds ratio (0.262), while Albuquerque has the highest (1.77).
However, Albuquerque has a wide confidence interval that includes 1.
Overall, homicides involving male victims tend to have lower odds of
being resolved than those involving female victims in most cities.

# Problem 2

## data preparation

``` r
data("weather_df")
weather_df
```

    ## # A tibble: 2,190 × 6
    ##    name           id          date        prcp  tmax  tmin
    ##    <chr>          <chr>       <date>     <dbl> <dbl> <dbl>
    ##  1 CentralPark_NY USW00094728 2021-01-01   157   4.4   0.6
    ##  2 CentralPark_NY USW00094728 2021-01-02    13  10.6   2.2
    ##  3 CentralPark_NY USW00094728 2021-01-03    56   3.3   1.1
    ##  4 CentralPark_NY USW00094728 2021-01-04     5   6.1   1.7
    ##  5 CentralPark_NY USW00094728 2021-01-05     0   5.6   2.2
    ##  6 CentralPark_NY USW00094728 2021-01-06     0   5     1.1
    ##  7 CentralPark_NY USW00094728 2021-01-07     0   5    -1  
    ##  8 CentralPark_NY USW00094728 2021-01-08     0   2.8  -2.7
    ##  9 CentralPark_NY USW00094728 2021-01-09     0   2.8  -4.3
    ## 10 CentralPark_NY USW00094728 2021-01-10     0   5    -1.6
    ## # ℹ 2,180 more rows

``` r
weather_df |>
  summarize(
    n_observations = n(),
    missing_tmax = sum(is.na(tmax)),
    missing_tmin = sum(is.na(tmin)),
    missing_prcp = sum(is.na(prcp))
  )
```

    ## # A tibble: 1 × 4
    ##   n_observations missing_tmax missing_tmin missing_prcp
    ##            <int>        <int>        <int>        <int>
    ## 1           2190           17           17           15

``` r
weather_clean =
  weather_df |>
  select(tmax, tmin, prcp) |>
  drop_na()

weather_clean
```

    ## # A tibble: 2,171 × 3
    ##     tmax  tmin  prcp
    ##    <dbl> <dbl> <dbl>
    ##  1   4.4   0.6   157
    ##  2  10.6   2.2    13
    ##  3   3.3   1.1    56
    ##  4   6.1   1.7     5
    ##  5   5.6   2.2     0
    ##  6   5     1.1     0
    ##  7   5    -1       0
    ##  8   2.8  -2.7     0
    ##  9   2.8  -4.3     0
    ## 10   5    -1.6     0
    ## # ℹ 2,161 more rows

## bootstrap sampling

``` r
set.seed(123)

bootstrap_df =
  weather_clean |>
  modelr::bootstrap(n = 5000) |>
  mutate(
    models = map(
      strap,
      \(df) lm(tmax ~ tmin + prcp, data = df)
    ),
    glance_results = map(models, broom::glance),
    tidy_results = map(models, broom::tidy)
  )
bootstrap_df
```

    ## # A tibble: 5,000 × 5
    ##    strap                  .id   models glance_results    tidy_results    
    ##    <list>                 <chr> <list> <list>            <list>          
    ##  1 <resample [2,171 x 3]> 0001  <lm>   <tibble [1 × 12]> <tibble [3 × 5]>
    ##  2 <resample [2,171 x 3]> 0002  <lm>   <tibble [1 × 12]> <tibble [3 × 5]>
    ##  3 <resample [2,171 x 3]> 0003  <lm>   <tibble [1 × 12]> <tibble [3 × 5]>
    ##  4 <resample [2,171 x 3]> 0004  <lm>   <tibble [1 × 12]> <tibble [3 × 5]>
    ##  5 <resample [2,171 x 3]> 0005  <lm>   <tibble [1 × 12]> <tibble [3 × 5]>
    ##  6 <resample [2,171 x 3]> 0006  <lm>   <tibble [1 × 12]> <tibble [3 × 5]>
    ##  7 <resample [2,171 x 3]> 0007  <lm>   <tibble [1 × 12]> <tibble [3 × 5]>
    ##  8 <resample [2,171 x 3]> 0008  <lm>   <tibble [1 × 12]> <tibble [3 × 5]>
    ##  9 <resample [2,171 x 3]> 0009  <lm>   <tibble [1 × 12]> <tibble [3 × 5]>
    ## 10 <resample [2,171 x 3]> 0010  <lm>   <tibble [1 × 12]> <tibble [3 × 5]>
    ## # ℹ 4,990 more rows

## bootstrap estimates

``` r
bootstrap_estimates =
  bootstrap_df |>
  mutate(
    r_squared = map_dbl(glance_results, \(df) df$r.squared)
  ) |>
  select(.id, r_squared, tidy_results) |>
  unnest(tidy_results) |>
  filter(term %in% c("tmin", "prcp")) |>
  select(.id, r_squared, term, estimate) |>
  pivot_wider(names_from = term, values_from = estimate) |>
  mutate(beta_product = tmin * prcp) |>
  select(.id, r_squared, beta_product)

bootstrap_estimates
```

    ## # A tibble: 5,000 × 3
    ##    .id   r_squared beta_product
    ##    <chr>     <dbl>        <dbl>
    ##  1 0001      0.936     -0.00638
    ##  2 0002      0.939     -0.00477
    ##  3 0003      0.943     -0.00655
    ##  4 0004      0.946     -0.00537
    ##  5 0005      0.941     -0.00730
    ##  6 0006      0.941     -0.00723
    ##  7 0007      0.942     -0.00843
    ##  8 0008      0.940     -0.00731
    ##  9 0009      0.940     -0.00526
    ## 10 0010      0.939     -0.00494
    ## # ℹ 4,990 more rows

## distribution of bootstrap estimates

``` r
bootstrap_estimates |>
  ggplot(aes(x = r_squared)) +
  geom_density(fill = "green", color = "darkgreen", alpha = 0.5) +
  labs(
    title = "Bootstrap Distribution of R-squared",
    x = "R-squared",
    y = "Density"
  ) +
  theme_minimal()
```

![](Untitled_files/figure-gfm/unnamed-chunk-11-1.png)<!-- --> The
bootstrap distribution of R-squared is approximately bell-shaped with a
slight left skew. Most estimates are concentrated around 0.941. The
narrow distribution suggests that the R-squared estimates are relatively
stable across bootstrap samples.

``` r
bootstrap_estimates |>
  ggplot(aes(x = beta_product)) +
  geom_density(fill = "pink", color = "purple", alpha = 0.5) +
  labs(
    title = "Bootstrap Distribution of Beta Product",
    x = expression(hat(beta)[1] * hat(beta)[2]),
    y = "Density"
  ) +
  theme_minimal()
```

![](Untitled_files/figure-gfm/unnamed-chunk-12-1.png)<!-- --> The
bootstrap distribution of the product of the two regression coefficients
is approximately bell-shaped with a slight left skew. Most estimates are
concentrated around −0.0055. The estimates are consistently negative,
suggesting that the two regression coefficients have opposite signs.

## bootstrap confidence intervals

``` r
bootstrap_ci =
  bootstrap_estimates |>
  pivot_longer(
    cols = c(r_squared, beta_product),
    names_to = "statistic",
    values_to = "estimate"
  ) |>
  group_by(statistic) |>
  summarize(
    conf.low = quantile(estimate, 0.025),
    conf.high = quantile(estimate, 0.975),
    .groups = "drop"
  )

bootstrap_ci |>
  knitr::kable(digits = 5)
```

| statistic    | conf.low | conf.high |
|:-------------|---------:|----------:|
| beta_product | -0.00821 |  -0.00373 |
| r_squared    |  0.93439 |   0.94665 |

Based on 5,000 bootstrap samples, the 95% confidence interval for
R-squared is (0.93439, 0.94665), and the 95% confidence interval for the
product of the regression coefficients is (−0.00821, −0.00373). The
relatively high R-squared values indicate that the model explains most
of the variation in maximum temperature. The confidence interval for the
beta product does not include zero, suggesting a negative product of the
two regression coefficients.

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

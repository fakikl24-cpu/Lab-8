Lab 07 - Conveying the right message through visualisation
================
Kryschelle Fakir
5/04/2026

### Load packages and data

``` r
library(tidyverse)
```

    ## ── Attaching core tidyverse packages ──────────────────────── tidyverse 2.0.0 ──
    ## ✔ dplyr     1.1.4     ✔ readr     2.1.6
    ## ✔ forcats   1.0.1     ✔ stringr   1.6.0
    ## ✔ ggplot2   4.0.1     ✔ tibble    3.3.1
    ## ✔ lubridate 1.9.4     ✔ tidyr     1.3.2
    ## ✔ purrr     1.2.1     
    ## ── Conflicts ────────────────────────────────────────── tidyverse_conflicts() ──
    ## ✖ dplyr::filter() masks stats::filter()
    ## ✖ dplyr::lag()    masks stats::lag()
    ## ℹ Use the conflicted package (<http://conflicted.r-lib.org/>) to force all conflicts to become errors

``` r
library(scales)
```

    ## 
    ## Attaching package: 'scales'
    ## 
    ## The following object is masked from 'package:purrr':
    ## 
    ##     discard
    ## 
    ## The following object is masked from 'package:readr':
    ## 
    ##     col_factor

``` r
library(lubridate)
library(zoo)
```

    ## Warning: package 'zoo' was built under R version 4.5.3

    ## 
    ## Attaching package: 'zoo'
    ## 
    ## The following objects are masked from 'package:base':
    ## 
    ##     as.Date, as.Date.numeric

``` r
df <- read_csv("kansas_grouped_rolling_avg.csv")
```

    ## Rows: 46 Columns: 3
    ## ── Column specification ────────────────────────────────────────────────────────
    ## Delimiter: ","
    ## chr  (1): mask_mandate
    ## dbl  (1): rolling_avg
    ## date (1): date
    ## 
    ## ℹ Use `spec()` to retrieve the full column specification for this data.
    ## ℹ Specify the column types or set `show_col_types = FALSE` to quiet this message.

### Exercise 1

From the title, subtitle, and the axis labels, it looks like the data
comes from the Kansas State Department of Health and Enviroment.
However, the scales for the Mask and the No Mask sides are different,
making the relationship appear larger than it (possibly) actually is.
The dates are from mid-July to early August in 2020, around the extreme
time points for Covid and when quarantine first started. The ‘Per 100k
population’ suggests that only counties with 100k or more people were
considered in the data but does not account for smaller counties.

From what I can understand from the article, it seems that the case data
comes from USAFacts (as opposed to the state department of health) and
an important difference between the mask mandated and non mask mandated
counties were primarily due to urban versus rural environments.

### Exercise 2

``` r
cases_raw <- read_csv(
  "https://static.usafacts.org/public/data/covid-19/covid_confirmed_usafacts.csv",
  show_col_types = FALSE
)
pop_raw <- read_csv(
  "https://static.usafacts.org/public/data/covid-19/covid_county_population_usafacts.csv",
  show_col_types = FALSE
)

kansas_cases <- cases_raw %>%
  filter(State == "KS", countyFIPS != 0) %>%
  pivot_longer(
    cols = -c(countyFIPS, `County Name`, State, StateFIPS), 
    names_to = "date",
    values_to = "cumulative_cases"
  ) %>%
  mutate(date = ymd(date)) %>%
  select(countyFIPS, `County Name`, date, cumulative_cases)

kansas_pop <- pop_raw %>%
  filter(State == "KS", countyFIPS != 0) %>%
  select(countyFIPS, `County Name`, population)

head(kansas_cases)
```

    ## # A tibble: 6 × 4
    ##   countyFIPS `County Name` date       cumulative_cases
    ##        <dbl> <chr>         <date>                <dbl>
    ## 1      20001 Allen County  2020-01-22                0
    ## 2      20001 Allen County  2020-01-23                0
    ## 3      20001 Allen County  2020-01-24                0
    ## 4      20001 Allen County  2020-01-25                0
    ## 5      20001 Allen County  2020-01-26                0
    ## 6      20001 Allen County  2020-01-27                0

``` r
head(kansas_pop)
```

    ## # A tibble: 6 × 3
    ##   countyFIPS `County Name`   population
    ##        <dbl> <chr>                <dbl>
    ## 1      20001 Allen County         12369
    ## 2      20003 Anderson County       7858
    ## 3      20005 Atchison County      16073
    ## 4      20007 Barber County         4427
    ## 5      20009 Barton County        25779
    ## 6      20011 Bourbon County       14534

## Exercise 3

``` r
ks_subset <- kansas_cases %>%
  filter(date >= "2020-07-05" & date <= "2020-08-03")

ks_daily <- ks_subset %>%
  group_by(countyFIPS) %>%
  arrange(date) %>%
  mutate(daily_new_cases = cumulative_cases - lag(cumulative_cases)) %>%
  filter(!is.na(daily_new_cases)) %>%
  ungroup()

mandate <- c("Allen", "Atchison", "Bourbon", "Crawford", "Dickinson", 
                  "Douglas", "Franklin", "Geary", "Gove", "Harvey", "Jewell", 
                  "Johnson", "Mitchell", "Montgomery", "Morris", "Pratt", 
                  "Reno", "Republic", "Saline", "Scott", "Sedgwick", 
                  "Shawnee", "Stanton", "Wyandotte")

ks_names_fixed <- ks_daily %>%
  mutate(
    clean_name = str_remove(`County Name`, " County"),
    mandate = ifelse(clean_name %in% mandate, "Mask", "No Mask")
  )

kansas_final <- ks_names_fixed %>%
  left_join(kansas_pop, by = "countyFIPS")

head(kansas_final)
```

    ## # A tibble: 6 × 9
    ##   countyFIPS `County Name.x` date       cumulative_cases daily_new_cases
    ##        <dbl> <chr>           <date>                <dbl>           <dbl>
    ## 1      20001 Allen County    2020-07-06                5               1
    ## 2      20003 Anderson County 2020-07-06                5               1
    ## 3      20005 Atchison County 2020-07-06               40               6
    ## 4      20007 Barber County   2020-07-06                2               1
    ## 5      20009 Barton County   2020-07-06               55               0
    ## 6      20011 Bourbon County  2020-07-06               35               8
    ## # ℹ 4 more variables: clean_name <chr>, mandate <chr>, `County Name.y` <chr>,
    ## #   population <dbl>

## Exercise 4

``` r
kansas_groups <- kansas_final %>%
  group_by(mandate, date) %>%
  summarize(
    total_new = sum(daily_new_cases),
    total_pop = sum(population)
  ) %>%
  ungroup()
```

    ## `summarise()` has grouped output by 'mandate'. You can override using the
    ## `.groups` argument.

``` r
kansas_rolling <- kansas_groups %>%
  mutate(per_100k = total_new / total_pop * 100000) %>%
  group_by(mandate) %>%
  mutate(rolling_avg = zoo::rollmean(per_100k, k = 7, fill = NA, align = "right")) %>%
  ungroup()

kansas_final_plot <- kansas_rolling %>%
  filter(date >= "2020-07-12") %>%
  drop_na(rolling_avg) %>%
  select(date, rolling_avg, mandate)

glimpse(kansas_final_plot)
```

    ## Rows: 46
    ## Columns: 3
    ## $ date        <date> 2020-07-12, 2020-07-13, 2020-07-14, 2020-07-15, 2020-07-1…
    ## $ rolling_avg <dbl> 24.291579, 19.031075, 18.980073, 19.825251, 19.111221, 19.…
    ## $ mandate     <chr> "Mask", "Mask", "Mask", "Mask", "Mask", "Mask", "Mask", "M…

``` r
ggplot(kansas_final_plot, aes(x = date, y = rolling_avg, color = mandate)) +
  geom_line(linewidth = 1) +
  scale_y_continuous(
    name = "Mask", 
    limits = c(15, 26), 
    breaks = seq(15, 25, 2),
    sec.axis = sec_axis(~ . - 11, name = "No Mask", breaks = seq(4, 14, 2))
  ) +
  labs(
    title = "Kansas COVID-19 7-Day Rolling Average of Daily Cases/Per 100K Population",
    subtitle = "Mask Counties Vs. No-Mask Mandate Counties",
    caption = "Source: Kansas Department of Health and Environment",
    x = NULL,
    y = NULL
  ) +
  scale_color_manual(values = c("Mask" = "orange", "No Mask" = "blue")) +
  theme_minimal() + 
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 45, hjust = 1)
  )
```

    ## Warning: Removed 23 rows containing missing values or values outside the scale range
    ## (`geom_line()`).

![](lab-07_files/figure-gfm/unnamed-chunk-3-1.png)<!-- -->

In this reconstruction section, I’m having a hard time getting the ‘No
Mask’ line to show up. I’m not quite sure how to fix the issue, either.

## Exercise 5

``` r
ggplot(kansas_final_plot, aes(x = date, y = rolling_avg, color = mandate)) +
  geom_line(linewidth = 1) +
  expand_limits(y = 0) +
    labs(
    title = "7-Day Rolling Average of Daily COVID-19 Cases",
    subtitle = "Comparing Counties with and without Mask Mandates on a Single Scale",
    x = "Date",
    y = "Daily New Cases per 100K Residents",
    color = "Group",
    caption = "Data Source: KDHE"
  ) +
  
  scale_color_manual(values = c("Mask" = "orange", "No Mask" = "blue")) +
  
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
```

![](lab-07_files/figure-gfm/unnamed-chunk-4-1.png)<!-- -->

From the graph, it suggests that cases across a week rolling average
were higher in Mask mandated counties compared to counties that did not
have a mask mandate.

This suggests that there is something specific about mask wearing
counties that leads to more cases. It is difficult to separate my
understanding and experience but I truly think that this discrepancy is
due to a third variable. Most notably, the characteristics of the area
may be driving this difference. In areas where masks are mandated, the
population may be more dense and the areas may be more urban.
Comparatively, the areas with no mask mandates may be more rural with
less dense populations.

## Exercise 6

The message here suggests that cases in mask mandated counties have more
confirmed Covid cases across a week period per 100k compared to counties
without a mask mandate. The scales of the y-axes and the variables used
contribute to this message. Additionally, showing the difference between
counties on the map clearly demonstrate the difference and aid in this
conclusion.

For my opposite visualization, I want to plot the cases for each day to
show the upward trend in overall cases increasing over time. This is a
suboptimal visualization simply because it’s visually confusing, even
though it technically shows the correct trend. The end goal is to
suggest that cases increased the “most” in August, although the steady
trend is most prevalent in the July dates.

``` r
ggplot(ks_subset, aes(x = date, y = cumulative_cases)) +
  geom_line(linewidth = 1) +
  expand_limits(y = 0) +
    labs(
    title = "Dates and Cases",
    subtitle = "Why August is the Most Dangerous Month",
    x = "Dates",
    y = "Cases",
    caption = "Data Source: KDHE"
  ) 
```

![](lab-07_files/figure-gfm/unnamed-chunk-5-1.png)<!-- -->

``` r
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
```

    ## <theme> List of 144
    ##  $ line                            : <ggplot2::element_line>
    ##   ..@ colour       : chr "black"
    ##   ..@ linewidth    : num 0.5
    ##   ..@ linetype     : num 1
    ##   ..@ lineend      : chr "butt"
    ##   ..@ linejoin     : chr "round"
    ##   ..@ arrow        : logi FALSE
    ##   ..@ arrow.fill   : chr "black"
    ##   ..@ inherit.blank: logi TRUE
    ##  $ rect                            : <ggplot2::element_rect>
    ##   ..@ fill         : chr "white"
    ##   ..@ colour       : chr "black"
    ##   ..@ linewidth    : num 0.5
    ##   ..@ linetype     : num 1
    ##   ..@ linejoin     : chr "round"
    ##   ..@ inherit.blank: logi TRUE
    ##  $ text                            : <ggplot2::element_text>
    ##   ..@ family       : chr ""
    ##   ..@ face         : chr "plain"
    ##   ..@ italic       : chr NA
    ##   ..@ fontweight   : num NA
    ##   ..@ fontwidth    : num NA
    ##   ..@ colour       : chr "black"
    ##   ..@ size         : num 11
    ##   ..@ hjust        : num 0.5
    ##   ..@ vjust        : num 0.5
    ##   ..@ angle        : num 0
    ##   ..@ lineheight   : num 0.9
    ##   ..@ margin       : <ggplot2::margin> num [1:4] 0 0 0 0
    ##   ..@ debug        : logi FALSE
    ##   ..@ inherit.blank: logi TRUE
    ##  $ title                           : <ggplot2::element_text>
    ##   ..@ family       : NULL
    ##   ..@ face         : NULL
    ##   ..@ italic       : chr NA
    ##   ..@ fontweight   : num NA
    ##   ..@ fontwidth    : num NA
    ##   ..@ colour       : NULL
    ##   ..@ size         : NULL
    ##   ..@ hjust        : NULL
    ##   ..@ vjust        : NULL
    ##   ..@ angle        : NULL
    ##   ..@ lineheight   : NULL
    ##   ..@ margin       : NULL
    ##   ..@ debug        : NULL
    ##   ..@ inherit.blank: logi TRUE
    ##  $ point                           : <ggplot2::element_point>
    ##   ..@ colour       : chr "black"
    ##   ..@ shape        : num 19
    ##   ..@ size         : num 1.5
    ##   ..@ fill         : chr "white"
    ##   ..@ stroke       : num 0.5
    ##   ..@ inherit.blank: logi TRUE
    ##  $ polygon                         : <ggplot2::element_polygon>
    ##   ..@ fill         : chr "white"
    ##   ..@ colour       : chr "black"
    ##   ..@ linewidth    : num 0.5
    ##   ..@ linetype     : num 1
    ##   ..@ linejoin     : chr "round"
    ##   ..@ inherit.blank: logi TRUE
    ##  $ geom                            : <ggplot2::element_geom>
    ##   ..@ ink        : chr "black"
    ##   ..@ paper      : chr "white"
    ##   ..@ accent     : chr "#3366FF"
    ##   ..@ linewidth  : num 0.5
    ##   ..@ borderwidth: num 0.5
    ##   ..@ linetype   : int 1
    ##   ..@ bordertype : int 1
    ##   ..@ family     : chr ""
    ##   ..@ fontsize   : num 3.87
    ##   ..@ pointsize  : num 1.5
    ##   ..@ pointshape : num 19
    ##   ..@ colour     : NULL
    ##   ..@ fill       : NULL
    ##  $ spacing                         : 'simpleUnit' num 5.5points
    ##   ..- attr(*, "unit")= int 8
    ##  $ margins                         : <ggplot2::margin> num [1:4] 5.5 5.5 5.5 5.5
    ##  $ aspect.ratio                    : NULL
    ##  $ axis.title                      : NULL
    ##  $ axis.title.x                    : <ggplot2::element_text>
    ##   ..@ family       : NULL
    ##   ..@ face         : NULL
    ##   ..@ italic       : chr NA
    ##   ..@ fontweight   : num NA
    ##   ..@ fontwidth    : num NA
    ##   ..@ colour       : NULL
    ##   ..@ size         : NULL
    ##   ..@ hjust        : NULL
    ##   ..@ vjust        : num 1
    ##   ..@ angle        : NULL
    ##   ..@ lineheight   : NULL
    ##   ..@ margin       : <ggplot2::margin> num [1:4] 2.75 0 0 0
    ##   ..@ debug        : NULL
    ##   ..@ inherit.blank: logi TRUE
    ##  $ axis.title.x.top                : <ggplot2::element_text>
    ##   ..@ family       : NULL
    ##   ..@ face         : NULL
    ##   ..@ italic       : chr NA
    ##   ..@ fontweight   : num NA
    ##   ..@ fontwidth    : num NA
    ##   ..@ colour       : NULL
    ##   ..@ size         : NULL
    ##   ..@ hjust        : NULL
    ##   ..@ vjust        : num 0
    ##   ..@ angle        : NULL
    ##   ..@ lineheight   : NULL
    ##   ..@ margin       : <ggplot2::margin> num [1:4] 0 0 2.75 0
    ##   ..@ debug        : NULL
    ##   ..@ inherit.blank: logi TRUE
    ##  $ axis.title.x.bottom             : NULL
    ##  $ axis.title.y                    : <ggplot2::element_text>
    ##   ..@ family       : NULL
    ##   ..@ face         : NULL
    ##   ..@ italic       : chr NA
    ##   ..@ fontweight   : num NA
    ##   ..@ fontwidth    : num NA
    ##   ..@ colour       : NULL
    ##   ..@ size         : NULL
    ##   ..@ hjust        : NULL
    ##   ..@ vjust        : num 1
    ##   ..@ angle        : num 90
    ##   ..@ lineheight   : NULL
    ##   ..@ margin       : <ggplot2::margin> num [1:4] 0 2.75 0 0
    ##   ..@ debug        : NULL
    ##   ..@ inherit.blank: logi TRUE
    ##  $ axis.title.y.left               : NULL
    ##  $ axis.title.y.right              : <ggplot2::element_text>
    ##   ..@ family       : NULL
    ##   ..@ face         : NULL
    ##   ..@ italic       : chr NA
    ##   ..@ fontweight   : num NA
    ##   ..@ fontwidth    : num NA
    ##   ..@ colour       : NULL
    ##   ..@ size         : NULL
    ##   ..@ hjust        : NULL
    ##   ..@ vjust        : num 1
    ##   ..@ angle        : num -90
    ##   ..@ lineheight   : NULL
    ##   ..@ margin       : <ggplot2::margin> num [1:4] 0 0 0 2.75
    ##   ..@ debug        : NULL
    ##   ..@ inherit.blank: logi TRUE
    ##  $ axis.text                       : <ggplot2::element_text>
    ##   ..@ family       : NULL
    ##   ..@ face         : NULL
    ##   ..@ italic       : chr NA
    ##   ..@ fontweight   : num NA
    ##   ..@ fontwidth    : num NA
    ##   ..@ colour       : chr "#4D4D4DFF"
    ##   ..@ size         : 'rel' num 0.8
    ##   ..@ hjust        : NULL
    ##   ..@ vjust        : NULL
    ##   ..@ angle        : NULL
    ##   ..@ lineheight   : NULL
    ##   ..@ margin       : NULL
    ##   ..@ debug        : NULL
    ##   ..@ inherit.blank: logi TRUE
    ##  $ axis.text.x                     : <ggplot2::element_text>
    ##   ..@ family       : NULL
    ##   ..@ face         : NULL
    ##   ..@ italic       : chr NA
    ##   ..@ fontweight   : num NA
    ##   ..@ fontwidth    : num NA
    ##   ..@ colour       : NULL
    ##   ..@ size         : NULL
    ##   ..@ hjust        : num 1
    ##   ..@ vjust        : num 1
    ##   ..@ angle        : num 45
    ##   ..@ lineheight   : NULL
    ##   ..@ margin       : <ggplot2::margin> num [1:4] 2.2 0 0 0
    ##   ..@ debug        : NULL
    ##   ..@ inherit.blank: logi FALSE
    ##  $ axis.text.x.top                 : <ggplot2::element_text>
    ##   ..@ family       : NULL
    ##   ..@ face         : NULL
    ##   ..@ italic       : chr NA
    ##   ..@ fontweight   : num NA
    ##   ..@ fontwidth    : num NA
    ##   ..@ colour       : NULL
    ##   ..@ size         : NULL
    ##   ..@ hjust        : NULL
    ##   ..@ vjust        : NULL
    ##   ..@ angle        : NULL
    ##   ..@ lineheight   : NULL
    ##   ..@ margin       : <ggplot2::margin> num [1:4] 0 0 4.95 0
    ##   ..@ debug        : NULL
    ##   ..@ inherit.blank: logi TRUE
    ##  $ axis.text.x.bottom              : <ggplot2::element_text>
    ##   ..@ family       : NULL
    ##   ..@ face         : NULL
    ##   ..@ italic       : chr NA
    ##   ..@ fontweight   : num NA
    ##   ..@ fontwidth    : num NA
    ##   ..@ colour       : NULL
    ##   ..@ size         : NULL
    ##   ..@ hjust        : NULL
    ##   ..@ vjust        : NULL
    ##   ..@ angle        : NULL
    ##   ..@ lineheight   : NULL
    ##   ..@ margin       : <ggplot2::margin> num [1:4] 4.95 0 0 0
    ##   ..@ debug        : NULL
    ##   ..@ inherit.blank: logi TRUE
    ##  $ axis.text.y                     : <ggplot2::element_text>
    ##   ..@ family       : NULL
    ##   ..@ face         : NULL
    ##   ..@ italic       : chr NA
    ##   ..@ fontweight   : num NA
    ##   ..@ fontwidth    : num NA
    ##   ..@ colour       : NULL
    ##   ..@ size         : NULL
    ##   ..@ hjust        : num 1
    ##   ..@ vjust        : NULL
    ##   ..@ angle        : NULL
    ##   ..@ lineheight   : NULL
    ##   ..@ margin       : <ggplot2::margin> num [1:4] 0 2.2 0 0
    ##   ..@ debug        : NULL
    ##   ..@ inherit.blank: logi TRUE
    ##  $ axis.text.y.left                : <ggplot2::element_text>
    ##   ..@ family       : NULL
    ##   ..@ face         : NULL
    ##   ..@ italic       : chr NA
    ##   ..@ fontweight   : num NA
    ##   ..@ fontwidth    : num NA
    ##   ..@ colour       : NULL
    ##   ..@ size         : NULL
    ##   ..@ hjust        : NULL
    ##   ..@ vjust        : NULL
    ##   ..@ angle        : NULL
    ##   ..@ lineheight   : NULL
    ##   ..@ margin       : <ggplot2::margin> num [1:4] 0 4.95 0 0
    ##   ..@ debug        : NULL
    ##   ..@ inherit.blank: logi TRUE
    ##  $ axis.text.y.right               : <ggplot2::element_text>
    ##   ..@ family       : NULL
    ##   ..@ face         : NULL
    ##   ..@ italic       : chr NA
    ##   ..@ fontweight   : num NA
    ##   ..@ fontwidth    : num NA
    ##   ..@ colour       : NULL
    ##   ..@ size         : NULL
    ##   ..@ hjust        : NULL
    ##   ..@ vjust        : NULL
    ##   ..@ angle        : NULL
    ##   ..@ lineheight   : NULL
    ##   ..@ margin       : <ggplot2::margin> num [1:4] 0 0 0 4.95
    ##   ..@ debug        : NULL
    ##   ..@ inherit.blank: logi TRUE
    ##  $ axis.text.theta                 : NULL
    ##  $ axis.text.r                     : <ggplot2::element_text>
    ##   ..@ family       : NULL
    ##   ..@ face         : NULL
    ##   ..@ italic       : chr NA
    ##   ..@ fontweight   : num NA
    ##   ..@ fontwidth    : num NA
    ##   ..@ colour       : NULL
    ##   ..@ size         : NULL
    ##   ..@ hjust        : num 0.5
    ##   ..@ vjust        : NULL
    ##   ..@ angle        : NULL
    ##   ..@ lineheight   : NULL
    ##   ..@ margin       : <ggplot2::margin> num [1:4] 0 2.2 0 2.2
    ##   ..@ debug        : NULL
    ##   ..@ inherit.blank: logi TRUE
    ##  $ axis.ticks                      : <ggplot2::element_blank>
    ##  $ axis.ticks.x                    : NULL
    ##  $ axis.ticks.x.top                : NULL
    ##  $ axis.ticks.x.bottom             : NULL
    ##  $ axis.ticks.y                    : NULL
    ##  $ axis.ticks.y.left               : NULL
    ##  $ axis.ticks.y.right              : NULL
    ##  $ axis.ticks.theta                : NULL
    ##  $ axis.ticks.r                    : NULL
    ##  $ axis.minor.ticks.x.top          : NULL
    ##  $ axis.minor.ticks.x.bottom       : NULL
    ##  $ axis.minor.ticks.y.left         : NULL
    ##  $ axis.minor.ticks.y.right        : NULL
    ##  $ axis.minor.ticks.theta          : NULL
    ##  $ axis.minor.ticks.r              : NULL
    ##  $ axis.ticks.length               : 'rel' num 0.5
    ##  $ axis.ticks.length.x             : NULL
    ##  $ axis.ticks.length.x.top         : NULL
    ##  $ axis.ticks.length.x.bottom      : NULL
    ##  $ axis.ticks.length.y             : NULL
    ##  $ axis.ticks.length.y.left        : NULL
    ##  $ axis.ticks.length.y.right       : NULL
    ##  $ axis.ticks.length.theta         : NULL
    ##  $ axis.ticks.length.r             : NULL
    ##  $ axis.minor.ticks.length         : 'rel' num 0.75
    ##  $ axis.minor.ticks.length.x       : NULL
    ##  $ axis.minor.ticks.length.x.top   : NULL
    ##  $ axis.minor.ticks.length.x.bottom: NULL
    ##  $ axis.minor.ticks.length.y       : NULL
    ##  $ axis.minor.ticks.length.y.left  : NULL
    ##  $ axis.minor.ticks.length.y.right : NULL
    ##  $ axis.minor.ticks.length.theta   : NULL
    ##  $ axis.minor.ticks.length.r       : NULL
    ##  $ axis.line                       : <ggplot2::element_blank>
    ##  $ axis.line.x                     : NULL
    ##  $ axis.line.x.top                 : NULL
    ##  $ axis.line.x.bottom              : NULL
    ##  $ axis.line.y                     : NULL
    ##  $ axis.line.y.left                : NULL
    ##  $ axis.line.y.right               : NULL
    ##  $ axis.line.theta                 : NULL
    ##  $ axis.line.r                     : NULL
    ##  $ legend.background               : <ggplot2::element_blank>
    ##  $ legend.margin                   : NULL
    ##  $ legend.spacing                  : 'rel' num 2
    ##  $ legend.spacing.x                : NULL
    ##  $ legend.spacing.y                : NULL
    ##  $ legend.key                      : <ggplot2::element_blank>
    ##  $ legend.key.size                 : 'simpleUnit' num 1.2lines
    ##   ..- attr(*, "unit")= int 3
    ##  $ legend.key.height               : NULL
    ##  $ legend.key.width                : NULL
    ##  $ legend.key.spacing              : NULL
    ##  $ legend.key.spacing.x            : NULL
    ##  $ legend.key.spacing.y            : NULL
    ##  $ legend.key.justification        : NULL
    ##  $ legend.frame                    : NULL
    ##  $ legend.ticks                    : NULL
    ##  $ legend.ticks.length             : 'rel' num 0.2
    ##  $ legend.axis.line                : NULL
    ##  $ legend.text                     : <ggplot2::element_text>
    ##   ..@ family       : NULL
    ##   ..@ face         : NULL
    ##   ..@ italic       : chr NA
    ##   ..@ fontweight   : num NA
    ##   ..@ fontwidth    : num NA
    ##   ..@ colour       : NULL
    ##   ..@ size         : 'rel' num 0.8
    ##   ..@ hjust        : NULL
    ##   ..@ vjust        : NULL
    ##   ..@ angle        : NULL
    ##   ..@ lineheight   : NULL
    ##   ..@ margin       : NULL
    ##   ..@ debug        : NULL
    ##   ..@ inherit.blank: logi TRUE
    ##  $ legend.text.position            : NULL
    ##  $ legend.title                    : <ggplot2::element_text>
    ##   ..@ family       : NULL
    ##   ..@ face         : NULL
    ##   ..@ italic       : chr NA
    ##   ..@ fontweight   : num NA
    ##   ..@ fontwidth    : num NA
    ##   ..@ colour       : NULL
    ##   ..@ size         : NULL
    ##   ..@ hjust        : num 0
    ##   ..@ vjust        : NULL
    ##   ..@ angle        : NULL
    ##   ..@ lineheight   : NULL
    ##   ..@ margin       : NULL
    ##   ..@ debug        : NULL
    ##   ..@ inherit.blank: logi TRUE
    ##  $ legend.title.position           : NULL
    ##  $ legend.position                 : chr "right"
    ##  $ legend.position.inside          : NULL
    ##  $ legend.direction                : NULL
    ##  $ legend.byrow                    : NULL
    ##  $ legend.justification            : chr "center"
    ##  $ legend.justification.top        : NULL
    ##  $ legend.justification.bottom     : NULL
    ##  $ legend.justification.left       : NULL
    ##  $ legend.justification.right      : NULL
    ##  $ legend.justification.inside     : NULL
    ##   [list output truncated]
    ##  @ complete: logi TRUE
    ##  @ validate: logi TRUE

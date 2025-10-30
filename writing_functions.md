Writing Functions
================

## Start small

everyone loves z scores

``` r
x_vec = rnorm(20, mean = 10, sd = 3.5)

(x_vec - mean(x_vec)) / sd(x_vec)
```

    ##  [1] -1.11069883 -0.59546487 -1.92983406 -1.11869723  0.45945613  1.01314726
    ##  [7]  0.61918548 -0.66400360  0.41942994  0.25979546 -0.89503715 -0.07609379
    ## [13]  0.36012890  0.86702024  1.66883804  0.52654712 -1.01641218 -0.48429019
    ## [19]  2.00449229 -0.30750895

Write a function to compute z scores.

``` r
z_scores = function(x) {
  
  if (!is.numeric(x)) {
    stop("The input x should be numeric")
  }
  
  if (length(x) < 5) {
    stop("Only compute z scores when the input has 5 or more numbers")
  }
  
  z = (x - mean(x)) / sd(x)  
  
  z
  
}
```

Let’s try our function

``` r
z_scores(x = x_vec)
```

    ##  [1] -1.11069883 -0.59546487 -1.92983406 -1.11869723  0.45945613  1.01314726
    ##  [7]  0.61918548 -0.66400360  0.41942994  0.25979546 -0.89503715 -0.07609379
    ## [13]  0.36012890  0.86702024  1.66883804  0.52654712 -1.01641218 -0.48429019
    ## [19]  2.00449229 -0.30750895

``` r
num_vec = rnorm(123, mean = 14, sd = 0.4)

z_scores(x = num_vec)
```

    ##   [1] -0.667976795  0.095808423  0.586260742 -0.499640343 -0.810893685
    ##   [6] -1.318334796 -0.241700943  0.054754291 -0.517954958  0.623038232
    ##  [11]  2.294085222 -0.961783068  0.003989134  1.473459869 -0.716299219
    ##  [16] -1.307696414 -0.021518515  1.892568344 -1.361551136 -0.481330157
    ##  [21] -0.254921102  1.806752706  0.749210485 -0.224623495 -0.680091090
    ##  [26] -0.980114081  0.299432815  0.392197928 -0.503351094  1.000902718
    ##  [31] -0.803021735  1.480616492 -0.927344897  1.549110145 -1.075152322
    ##  [36]  1.238695253 -1.111748941  0.092622886 -0.722635546 -0.307485019
    ##  [41]  1.660743633  2.276041453  0.744244426 -0.431430180  1.017934156
    ##  [46] -1.160891204  0.362623308 -0.321552934 -0.064490455 -0.712839317
    ##  [51]  0.811484334 -0.569373607 -1.042932048  1.263929585  0.533139393
    ##  [56] -0.071998083  0.573204697 -0.444034942 -0.483692682  0.494298344
    ##  [61]  0.302139226 -1.314432202 -0.581943150 -0.637940045 -0.100642530
    ##  [66] -1.257694031 -1.315680169  0.964705823 -2.114488369 -1.119383271
    ##  [71] -0.339737639  0.346714462  0.088914783 -0.291651854  0.642724921
    ##  [76] -0.519452490  0.208087212 -1.634174613 -0.755161052 -1.336081824
    ##  [81] -1.481883570 -2.448515018  2.062921552  0.016532901  1.072067424
    ##  [86] -1.427703285 -0.219213314 -1.010542997 -0.018330625  0.130389195
    ##  [91]  0.180611998  0.116330394  0.422989425  0.694704934  0.905033980
    ##  [96] -1.574819746  0.908943760  1.299602181 -0.551027851  0.650436759
    ## [101] -0.169533945 -0.777290813 -1.509759857  0.934557128  0.283469229
    ## [106] -0.266312007  0.439291440  0.805480988 -0.432897404  0.050709232
    ## [111]  1.138075045  0.698841638  1.164374547  1.883639880  1.561288265
    ## [116] -1.169446150 -0.007151020 -0.138020208 -0.857577505 -0.523957688
    ## [121]  1.086231796  2.555090256  0.716801660

Let’s break our function…

``` r
z_scores(3)
```

    ## Error in z_scores(3): Only compute z scores when the input has 5 or more numbers

``` r
z_scores("my name is maria")
```

    ## Error in z_scores("my name is maria"): The input x should be numeric

## Let’s compute some stuff

Let’s compute and return the mean and sd of a numeric vector

``` r
mean_and_sd = function(x) {
  
    if (!is.numeric(x)) {
    stop("The input x should be numeric")
  }
  
  if (length(x) < 5) {
    stop("Only compute mean and sd when the input has 5 or more numbers")
  }
  
  mean_x = mean(x, na.rm = TRUE)
  sd_x = sd(x, na.rm = TRUE)
  
  c(mean_x, sd_x)
  
  tibble(
  mean = mean_x,
  sd = sd_x)
}

mean_and_sd(x_vec)
```

    ## # A tibble: 1 × 2
    ##    mean    sd
    ##   <dbl> <dbl>
    ## 1  10.9  4.36

## Make up data…

Let’s *simulate* some data

``` r
sim_df <-
  tibble(
    x = rnorm(n = 300, mean = 5, sd = 2)
  )

sim_df |> 
  summarize(
    mu_hat = mean(x), 
    sigma_hat = sd(x)
  )
```

    ## # A tibble: 1 × 2
    ##   mu_hat sigma_hat
    ##    <dbl>     <dbl>
    ## 1   4.91      1.96

Write a function to do simualtions.

The inputs are

- `n_subj` is numer of subjects
- `mu` is the true mean
- `sigma` is the true sd

Function simulates data from a normal and computes sample mean and sd.

(We wrote this in a code chunk last time; now it’s being sourced)

``` r
source("source/sim_mean_sd.R")
```

Let’s run this function.

``` r
sim_mean_sd(mu = 48, 50) # can order is whatever way you want, if you don't specify input will choose first input without default value
```

    ## # A tibble: 1 × 2
    ##   mu_hat sigma_hat
    ##    <dbl>     <dbl>
    ## 1   47.9      2.30

Import the LoTR data

``` r
fellowship_ring = 
  read_excel("data/LotR_Words.xlsx", range = "B3:D6") |> 
  mutate(movie = "Followship of the Ring")

two_towers = 
  read_excel("data/LotR_Words.xlsx", range = "F3:H6") |> 
  mutate(movie = "Two Towers")

return_of_the_kings = 
  read_excel("data/LotR_Words.xlsx", range = "J3:L6") |> 
  mutate(movie = "Return of the King")



lotr_df <-
  bind_rows(fellowship_ring, two_towers, return_of_the_kings)
```

Function

``` r
lotr_import = function(cell_range, movie_title) { # can add path 
  
  df <-
    read_excel("data/LotR_Words.xlsx", range = cell_range) |> 
    mutate(movie = movie_title)
  
  df
   
}

fellowship = lotr_import(cell_range = "B3:D6", movie_title = "Fellowship")
two_towers = lotr_import(cell_range = "F3:H6", movie_title = "Two Towers")
return = lotr_import(cell_range = "J3:L6", movie_title = "Return of the King")

bind_rows(fellowship, two_towers, return)
```

    ## # A tibble: 9 × 4
    ##   Race   Female  Male movie             
    ##   <chr>   <dbl> <dbl> <chr>             
    ## 1 Elf      1229   971 Fellowship        
    ## 2 Hobbit     14  3644 Fellowship        
    ## 3 Man         0  1995 Fellowship        
    ## 4 Elf       331   513 Two Towers        
    ## 5 Hobbit      0  2463 Two Towers        
    ## 6 Man       401  3589 Two Towers        
    ## 7 Elf       183   510 Return of the King
    ## 8 Hobbit      2  2673 Return of the King
    ## 9 Man       268  2459 Return of the King

Look at one more example

``` r
nsduh_url = "http://samhda.s3-us-gov-west-1.amazonaws.com/s3fs-public/field-uploads/2k15StateFiles/NSDUHsaeShortTermCHG2015.htm"

nsduh_html = read_html(nsduh_url)

data_marj_year = 
  nsduh_html |> 
  html_table() |> 
  nth(1) |>
  slice(-1) |> 
  select(-contains("P Value")) |>
  pivot_longer(
    -State,
    names_to = "age_year", 
    values_to = "percent") |>
  separate(age_year, into = c("age", "year"), sep = "\\(") |>
  mutate(
    year = str_replace(year, "\\)", ""),
    percent = str_replace(percent, "[a-c]$", ""),
    percent = as.numeric(percent)) |>
  filter(!(State %in% c("Total U.S.", "Northeast", "Midwest", "South", "West")))


data_marj_month = 
  nsduh_html |> 
  html_table() |> 
  nth(2) |>
  slice(-1) |> 
  select(-contains("P Value")) |>
  pivot_longer(
    -State,
    names_to = "age_year", 
    values_to = "percent") |>
  separate(age_year, into = c("age", "year"), sep = "\\(") |>
  mutate(
    year = str_replace(year, "\\)", ""),
    percent = str_replace(percent, "[a-c]$", ""),
    percent = as.numeric(percent)) |>
  filter(!(State %in% c("Total U.S.", "Northeast", "Midwest", "South", "West")))


data_marj_first = 
  nsduh_html |> 
  html_table() |> 
  nth(3) |>
  slice(-1) |> 
  select(-contains("P Value")) |>
  pivot_longer(
    -State,
    names_to = "age_year", 
    values_to = "percent") |>
  separate(age_year, into = c("age", "year"), sep = "\\(") |>
  mutate(
    year = str_replace(year, "\\)", ""),
    percent = str_replace(percent, "[a-c]$", ""),
    percent = as.numeric(percent)) |>
  filter(!(State %in% c("Total U.S.", "Northeast", "Midwest", "South", "West")))
```

Write an import function

``` r
nsduh_import = function(html, table_num) {
  
  data = 
    html |> 
    html_table() |> 
    nth(table_num) |>
    slice(-1) |> 
    select(-contains("P Value")) |>
    pivot_longer(
      -State,
      names_to = "age_year", 
      values_to = "percent") |>
    separate(age_year, into = c("age", "year"), sep = "\\(") |>
    mutate(
      year = str_replace(year, "\\)", ""),
      percent = str_replace(percent, "[a-c]$", ""),
      percent = as.numeric(percent)) |>
    filter(!(State %in% c("Total U.S.", "Northeast", "Midwest", "South", "West")))
  
  data
  
}

nsduh_import(nsduh_html, table_num = 1)
```

    ## # A tibble: 510 × 4
    ##    State   age   year      percent
    ##    <chr>   <chr> <chr>       <dbl>
    ##  1 Alabama 12+   2013-2014    9.98
    ##  2 Alabama 12+   2014-2015    9.6 
    ##  3 Alabama 12-17 2013-2014    9.9 
    ##  4 Alabama 12-17 2014-2015    9.71
    ##  5 Alabama 18-25 2013-2014   27.0 
    ##  6 Alabama 18-25 2014-2015   26.1 
    ##  7 Alabama 26+   2013-2014    7.1 
    ##  8 Alabama 26+   2014-2015    6.81
    ##  9 Alabama 18+   2013-2014    9.99
    ## 10 Alabama 18+   2014-2015    9.59
    ## # ℹ 500 more rows

``` r
nsduh_import(nsduh_html, table_num = 2)
```

    ## # A tibble: 510 × 4
    ##    State   age   year      percent
    ##    <chr>   <chr> <chr>       <dbl>
    ##  1 Alabama 12+   2013-2014    5.57
    ##  2 Alabama 12+   2014-2015    5.35
    ##  3 Alabama 12-17 2013-2014    4.98
    ##  4 Alabama 12-17 2014-2015    5.16
    ##  5 Alabama 18-25 2013-2014   15.0 
    ##  6 Alabama 18-25 2014-2015   14.3 
    ##  7 Alabama 26+   2013-2014    4.03
    ##  8 Alabama 26+   2014-2015    3.86
    ##  9 Alabama 18+   2013-2014    5.63
    ## 10 Alabama 18+   2014-2015    5.37
    ## # ℹ 500 more rows

``` r
nsduh_import(nsduh_html, table_num = 3)
```

    ## # A tibble: 510 × 4
    ##    State   age   year      percent
    ##    <chr>   <chr> <chr>       <dbl>
    ##  1 Alabama 12+   2013-2014    1.42
    ##  2 Alabama 12+   2014-2015    1.49
    ##  3 Alabama 12-17 2013-2014    4.46
    ##  4 Alabama 12-17 2014-2015    4.36
    ##  5 Alabama 18-25 2013-2014    6.04
    ##  6 Alabama 18-25 2014-2015    6.39
    ##  7 Alabama 26+   2013-2014    0.15
    ##  8 Alabama 26+   2014-2015    0.2 
    ##  9 Alabama 18+   2013-2014    0.95
    ## 10 Alabama 18+   2014-2015    1.05
    ## # ℹ 500 more rows

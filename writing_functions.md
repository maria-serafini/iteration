Writing Functions
================

## Start small

everyone loves z scores

``` r
x_vec = rnorm(20, mean = 10, sd = 3.5)

(x_vec - mean(x_vec)) / sd(x_vec)
```

    ##  [1]  1.29232295 -0.13739676  0.32892536  0.04369345 -0.65014249  1.83223090
    ##  [7] -0.08346804  0.73057586 -0.93147432  0.24223559  0.84454354  0.67251438
    ## [13]  0.66349399 -1.07702836 -2.71067052 -1.03062714  0.19593208  0.60796226
    ## [19] -0.52403796 -0.30958477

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

    ##  [1]  1.29232295 -0.13739676  0.32892536  0.04369345 -0.65014249  1.83223090
    ##  [7] -0.08346804  0.73057586 -0.93147432  0.24223559  0.84454354  0.67251438
    ## [13]  0.66349399 -1.07702836 -2.71067052 -1.03062714  0.19593208  0.60796226
    ## [19] -0.52403796 -0.30958477

``` r
num_vec = rnorm(123, mean = 14, sd = 0.4)

z_scores(x = num_vec)
```

    ##   [1]  1.022045700  0.483184728 -1.973803799  0.708195216 -1.346181109
    ##   [6]  0.013409865  1.095551332  0.416817088  0.879856382 -1.039821550
    ##  [11]  0.875831904  0.857309975  1.955080761 -0.283431163  0.131447011
    ##  [16]  0.922448877 -0.301979280 -1.075683451 -0.771065626 -0.372612292
    ##  [21]  0.430648847 -1.085979636  0.886040315  0.620137943 -0.093859003
    ##  [26]  1.163077830 -0.438519044 -0.429536674  0.014601126  0.008557082
    ##  [31]  0.636854985  0.808678131 -0.747052238 -1.692282057  1.326633204
    ##  [36] -0.546515707 -2.002183778 -0.766942493 -1.464332968 -1.157501046
    ##  [41] -0.881192320  0.101287301  1.605365412 -1.543368176  0.065052424
    ##  [46]  0.128362496 -1.115505820  0.290320705  0.178556998 -0.139381300
    ##  [51] -0.772719274  1.554531842 -1.506727834 -1.274821904  0.120967456
    ##  [56] -1.785305477 -0.710150090 -0.883344708  0.153440191 -1.404448635
    ##  [61]  0.201684198 -0.340850860  1.579903064 -0.476903816  0.519920068
    ##  [66] -0.466301844  1.592764156  1.299278024 -0.308317250 -0.682507776
    ##  [71]  0.652482843  0.269434051 -0.696006149  1.767271211 -0.183840113
    ##  [76] -2.413474827 -0.875035761  1.360018974  0.622652228  1.464159398
    ##  [81] -0.029408218 -0.910334126 -0.868632999  0.551334868 -0.275464832
    ##  [86]  0.209127508 -2.071737253 -0.258149808  2.071414601  1.393918565
    ##  [91]  0.857577744  0.117188258 -2.065753386  1.280673948  0.650907603
    ##  [96]  1.914058639 -0.369727367  0.429224084  0.471722051 -0.450374005
    ## [101]  0.475093034  0.769662744  0.302115024  1.028131058  0.621555376
    ## [106] -0.042963410 -1.819395776  0.158610946 -0.115044701 -1.434573248
    ## [111] -0.941134138  0.845356766 -0.099232873 -0.160925751  0.910593857
    ## [116]  0.050834179  0.128551094  0.542146189  1.992269754 -0.775699932
    ## [121] -0.774167217  0.287206406  0.669070252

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
    ## 1  9.72  2.24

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
    ## 1   5.14      1.81

Write a function to do simualtions.

The inputs are

- `n_subj` is numer of subjects
- `mu` is the true mean
- `sigma` is the true sd

Function simulates data from a normal and computes sample mean and sd.

``` r
sim_mean_sd = function(n_subj, mu = 3, sigma = 2) { # do not need to specify default values
  
   sim_df <-
     tibble(
       x = rnorm(n = n_subj, mean = mu, sd = sigma)
       )

   sim_df |> 
     summarize(
       mu_hat = mean(x), 
       sigma_hat = sd(x)
       )
  
}
```

Let’s run this function.

``` r
sim_mean_sd(mu = 48, 50) # can order is whatever way you want, if you don't specify input will choose first input without default value
```

    ## # A tibble: 1 × 2
    ##   mu_hat sigma_hat
    ##    <dbl>     <dbl>
    ## 1   48.3      1.79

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

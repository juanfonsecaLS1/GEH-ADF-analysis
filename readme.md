# Exploring variance of ADF using GEH


## Set-up

Loading packages

``` r
pkgs <- c("sf","tidyverse","rvest")
pak::pak(pkgs)
sapply(pkgs,require,character.only = TRUE)
```

## Download data

The data is publicly available in
“https://datamillnorth.org/dataset/leeds-annual-traffic-growth”

``` r
# Defining base url
base_url <- "https://datamillnorth.org/dataset/leeds-annual-traffic-growth"

# Reading the web
h <- read_html(base_url)

# Extracting the elements with the links to the data files
a <- h |>
  html_elements("div.dstripes") |> 
  html_elements("a")

# Extracting the path for downloading
file_urls <- a |> html_attr("href")


# Extracting and cleaning the names of the files
file_names <- a |> html_elements("span.has-text-weight-bold") |> html_text()
file_names_clean <- file_names |> str_remove_all("-|\\.csv") |> str_trim() |> str_replace_all("\\s","_") 

# Building a tibble with the files and urls

files_df <- tibble(file = file_names_clean,
                   url = file_urls)
```

``` r
selected_files <- files_df |> filter(str_detect(file,"2024|Locations"))

dir.create("00_data",showWarnings = FALSE)

for (i in seq_len(nrow(selected_files))){
  download.file(url = selected_files$url[i],
                destfile = paste0("00_data/",selected_files$file[i],".csv"),
                mode = "wb"
                  )
  Sys.sleep(runif(1,1,3))
}
```

## Loading data

``` r
file_paths <- list.files("00_data/",pattern = "\\d{4}",full.names = TRUE)
data_full <- lapply(file_paths,read_csv,lazy = FALSE, name_repair = "universal_quiet") |> bind_rows()
```

## Preliminary data cleaning

Checking if there are any issues flagged

``` r
data_full |> pull(Flag.Text) |> unique()
```

    [1] "Checked"            "Estimate,Checked"   "User Value,Checked"

Further pre-processing

``` r
data_clean <- data_full |> 
  select(-...10,-...11) |> 
  mutate(datetime = dmy_hm(Sdate),
         cosit_int = as.integer(Cosit),
         date = date(datetime))
```

``` r
adf <- data_clean |> 
  summarise(across(Volume,sum),.by = c(cosit_int,date))

aadf <- adf |> 
  summarise(aadf = mean(Volume),.by = cosit_int)
```

Checking the number of records for each site

``` r
adf |> 
  count(cosit_int) |> 
  pull(n) |> 
  hist()
```

![](readme_files/figure-commonmark/unnamed-chunk-8-1.png)

Checking the distribution of normalised adf for the sites with records
for more than 150 days

``` r
adf |>
  filter(n()>150,.by = cosit_int) |> 
  left_join(aadf,by = join_by(cosit_int)) |> 
  mutate(adf_norm = Volume/aadf) |> 
  ggplot(aes(factor(cosit_int),y = adf_norm))+
  geom_jitter()+
  coord_flip()
```

![](readme_files/figure-commonmark/unnamed-chunk-9-1.png)

We can evaluate the variance of daily flows using a common metric from
the transport modelling domain. The GEH is commonly used to compare
modelled traffic counts with observed counts, as in [TAG unit
M3.1](https://assets.publishing.service.gov.uk/media/67ed0e54e9c76fa33048c634/tag-m3-1-highway-assignment-modelling.pdf "TAG Highway assignment modelling")
(see 3.3.10)

``` r
adf |>
  filter(n()>150,.by = cosit_int) |> 
  left_join(aadf,by = join_by(cosit_int)) |> 
  mutate(geh = ((2*(Volume-aadf)^2)/(Volume+aadf))^0.5) |> 
  ggplot(aes(group = factor(cosit_int),y = geh,col = aadf))+
  coord_flip()+
  scale_y_sqrt(breaks = seq(0,260,20))+
  stat_ecdf()+
  geom_hline(yintercept = 5,linetype = "dashed")+
  theme_minimal()
```

![](readme_files/figure-commonmark/unnamed-chunk-10-1.png)

The standard GEH metric might not suitable for this comparison of daily
flows as its intended application is hourly counts comparison.
Alternatively, we can use a modified version of it, as proposed in
[https://journals.sagepub.com/doi/full/10.1177/0361198119838849](https://journals.sagepub.com/doi/full/10.1177/0361198119838849#bibr1-0361198119838849).
The following cumulative distribution plot illustrates the cumulative
distribution of scaled GEH with a scaling factor of $1,000$ (the
expected order of magnitude of the flows).

``` r
adf |>
  filter(n()>150,.by = cosit_int) |> 
  left_join(aadf,by = join_by(cosit_int)) |> 
  mutate(geh_sc = (((Volume-aadf)^2)/(aadf*1e3))^0.5) |> 
  ggplot(aes(group = factor(cosit_int),y = geh_sc,col = aadf))+
  coord_flip()+
  scale_y_sqrt(breaks = seq(0,10,1))+
  stat_ecdf()+
  geom_hline(yintercept = 3.6,linetype = "dashed")+
  theme_minimal()
```

![](readme_files/figure-commonmark/unnamed-chunk-11-1.png)

With the modified $GEH$, almost all observed daily flows are within the
expected range, in this case the average daily flow (AADF) of each site.
It is worth noting that the scaling factor was applied to all counts,
including the ones with AADF$>10,000$

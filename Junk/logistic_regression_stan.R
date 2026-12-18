# pacman::p_load(dplyr,tidyr,ggplot2,Rcpp,lubridate,stringr)

# library(RDNowcast)

data <- RDdata 

dateAnal <- "2026-07-09" |> as.Date()
# dateAnal <- "2026-01-01" |> as.Date()
recentdiff <- 4
recentRef <- dateAnal - recentdiff
ncsize <- 10

seqdates <- seq.Date(dateAnal - 4*7,dateAnal + 4*7,by = "week")
ncdates <- NCdates_create(data, dateAnal = dateAnal,NCdatesProp = seqdates)

#### Preparation of data for logistic regression
rm(datalogistic)

for(d in ncdates) {
  datatemp1 <- data |> 
    filter(reference_date <= (d - recentdiff)) |>
    mutate(week = floor_date(reference_date,unit = "week",week_start = 1)) |> 
    summarise(.by = "week",full = n()) |> tail(n = ncsize)
  
  datatemp <- data |> 
    filter(report_date < d, reference_date <= (d - recentdiff)) |>
    mutate(week = floor_date(reference_date,unit = "week",week_start = 1)) |> 
    summarise(.by = "week",obs = n()) |> tail(n = ncsize) |> 
    left_join(datatemp1, by = "week") |> 
    mutate(id = ncsize + 1 - row_number())
  
  if(!exists("datalogistic")) {
    datalogistic <- datatemp
  } else {
    datalogistic <- datalogistic |> 
      add_row(datatemp)
  }
}

datalogistic <- datalogistic |> as.data.frame() |> 
  mutate(logn2 = if_else(id <= 2,log(obs),0),
         logn1 = if_else(id <= 1,log(obs),0),
         logn3 = if_else(id <= 3,log(obs),0))

for(k in 1:9) {
  ls <- sapply(1:nrow(datalogistic),function(el) if_else(datalogistic$id[el]==k,1,0))
  assign(str_c("id",k),ls)
  eval(parse(text = str_c("datalogistic <- datalogistic |> 
                          mutate(id",k," = id",k,")")))
}


library(rstan) # or library(cmdstanr)

# Example aggregated data
df_agg <- data.frame(
  obs = datalogistic$obs,
  full = datalogistic$full,
  logn1 = datalogistic$logn1,
  logn2 = datalogistic$logn2,
  logn3 = datalogistic$logn3,
  id1 = datalogistic$id1,
  id2 = datalogistic$id2,
  id3 = datalogistic$id3,
  id4 = datalogistic$id4,
  id5 = datalogistic$id5,
  id6 = datalogistic$id6,
  id7 = datalogistic$id7,
  id8 = datalogistic$id8,
  id9 = datalogistic$id9
)

# Create design matrix (automatically adds intercept)
X <- model.matrix(~ logn3 + logn2 + logn1 + id1 + id2 + id3 +
                    id4 + id5 + id6 +
                    id7 + id8 + id9, data = df_agg)

stan_data <- list(
  N = nrow(df_agg),
  K = ncol(X),
  X = X,
  n = df_agg$full,
  y = df_agg$obs,
  id1 = df_agg$id1,
  id2 = df_agg$id2,
  id3 = df_agg$id3,
  id4 = df_agg$id4,
  id5 = df_agg$id5,
  id6 = df_agg$id6,
  id7 = df_agg$id7,
  id8 = df_agg$id8,
  id9 = df_agg$id9,
  logn1 = df_agg$ogn1,
  logn2 = df_agg$logn2
)

fit <- stan(
  file = "./Junk/logit_agg.stan",
  data = stan_data,
  chains = 4,
  iter = 2000
)


cnamesfit <- c("intercept","logn3","logn2","logn1","id1","id2","id3","id4","id5","id6","id7","id8","id9")

extract_fit <- extract(fit)[[1]]
colnames(extract_fit) <- cnamesfit

obs <- data |> 
  filter(report_date < dateAnal, reference_date <= recentRef) |>
  mutate(week = floor_date(reference_date,unit = "week",week_start = 1)) |> 
  summarise(.by = "week",obs = n()) |> tail(n = ncsize) |> pull(obs)
  

extract_fit1 <- extract_fit |> as.data.frame() |> 
  mutate(p10 = intercept + id9,
         p9 = intercept + id8,
         p8 = intercept + id7,
         p7 = intercept + id6,
         p6 = intercept + id5,
         p5 = intercept + id4,
         p4 = intercept + id3,
         p3 = intercept + id2 + logn3,
         p2 = intercept + id1 + logn3 + logn2,
         p1 = intercept + logn3 + logn2 + logn1,
         across(p1:p10, \(x) exp(x)/(1 + exp(x)))
         ) |> 
  select(num_range("p",10:1))

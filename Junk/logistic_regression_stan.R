# pacman::p_load(dplyr,tidyr,ggplot2,Rcpp,lubridate,stringr)

# library(RDNowcast)

data <- RDdata 

dateAnal <- "2026-07-09" |> as.Date()
# dateAnal <- "2026-01-01" |> as.Date()
recentdiff <- 4
recentRef <- dateAnal - recentdiff
ncsize <- 10

week_start <- dateAnal - 7
while(wday(week_start)!=2) {
  week_start <- week_start - 1
}

seqdates <- seq.Date(dateAnal - 364 - 25*7,dateAnal - 364 + 25*7,by = "week")
ncdates <- NCdates_create(data, dateAnal = dateAnal,NCdatesProp = seqdates)

###################################################################################################
###################################################################################################
##### Daten von Feiertagen
###################################################################################################
holidays <- lares::holidays(countries = "Germany",years = c(2023:2026)) |> 
  mutate(wd = wday(holiday),week = floor_date(holiday,unit = "week",week_start = 1),
         xmas = if_else(str_detect(holiday_name, pattern ="ristmas") | str_detect(holiday_name, pattern ="Steph"),1,0),
         nyear = if_else(str_detect(holiday_name, pattern ="New"),1,0)) |> 
  filter(national==TRUE,wd %in% 2:6) |> 
  select(date = holiday,holiday_name,week,xmas,nyear)
###################################################################################################
###################################################################################################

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
    mutate(id = ncsize - row_number())
  
  if(!exists("datalogistic")) {
    datalogistic <- datatemp
  } else {
    datalogistic <- datalogistic |> 
      add_row(datatemp)
  }
}

datalogistic <- datalogistic |> as.data.frame() |> 
  mutate(logn3 = if_else(id <= 2,log(obs),0),
         logn2 = if_else(id <= 1,log(obs),0),
         logn1 = if_else(id == 0,log(obs),0),
         holiday = if_else((week %in% holidays$week) & (id <= 1),1,0),
         xmas = if_else((week %in% holidays$week[holidays$xmas==1]) & (id <= 1),1,0),
         nyear = if_else((week %in% holidays$week[holidays$nyear==1]) & (id <= 1),1,0)
         )

for(k in 1:(ncsize - 1)) {
  ls <- sapply(1:nrow(datalogistic),function(el) if_else(datalogistic$id[el]==k,1,0))
  assign(str_c("id",k),ls)
  eval(parse(text = str_c("datalogistic <- datalogistic |> 
                          mutate(id",k," = id",k,")")))
}

dates <- seq.Date(week_start - (ncsize -1)*7,week_start, by = "week")

dataobs <- data |> 
  filter(report_date < recentRef, reference_date <= dateAnal) |>
  mutate(week = floor_date(reference_date,unit = "week",week_start = 1)) |> 
  summarise(.by = "week",obs = n()) |> tail(n = ncsize) |> 
  
  mutate(logn3 = if_else(id <= 2,log(obs),0),
         logn2 = if_else(id <= 1,log(obs),0),
         logn1 = if_else(id == 0,log(obs),0),
         holiday = if_else((week %in% holidays$week) & (id <= 1),1,0),
         xmas = if_else((week %in% holidays$week[holidays$xmas==1]) & (id <= 1),1,0),
         nyear = if_else((week %in% holidays$week[holidays$nyear==1]) & (id <= 1),1,0)
  )

for(k in 1:(ncsize - 1)) {
  ls <- sapply(1:nrow(datalogistic),function(el) if_else(datalogistic$id[el]==k,1,0))
  assign(str_c("id",k),ls)
  eval(parse(text = str_c("datalogistic <- datalogistic |> 
                          mutate(id",k," = id",k,")")))
}



library(rstan) # or library(cmdstanr)

# X <- model.matrix(~ logn1 + logn2 + id1 + id2 + id3 +
#                     id4 + id5 + id6 +
#                     id7 + id8 + id9, data = datalogistic)

stan_data <- list(
  N = nrow(datalogistic),
  K = ncol(X),
  X = X,
  n = datalogistic$full,
  y = datalogistic$obs,
  holiday = datalogistic$holiday,
  xmas = datalogistic$holxmax,
  nyear = datalogistic$nyear,
  id1 = datalogistic$id1,
  id2 = datalogistic$id2,
  id3 = datalogistic$id3,
  id4 = datalogistic$id4,
  id5 = datalogistic$id5,
  id6 = datalogistic$id6,
  id7 = datalogistic$id7,
  id8 = datalogistic$id8,
  id9 = datalogistic$id9,
  logn1 = datalogistic$ogn1,
  logn2 = datalogistic$logn2,
  logn3 = datalogistic$logn3
)

# Create design matrix (automatically adds intercept)
X <- model.matrix(~ logn1 + logn2 + logn3 + holiday + xmas + nyear + id1 + id2 + id3 +
                    id4 + id5 + id6 +
                    id7 + id8 + id9, data = datalogistic)


fit <- stan(
  file = "./Junk/logit_agg.stan",
  data = stan_data,
  chains = 4,
  iter = 2000
)

# print(fit)
cnamesfit <- c("b0","b1","b2","b3","b4","b5","b6","b7","b8","b9","b10","b11","b12","b13","b14","b15")

extract_fit <- extract(fit)[[1]]
colnames(extract_fit) <- cnamesfit

obsdata <- data |> 
  filter(report_date < dateAnal, reference_date <= recentRef) |>
  mutate(week = floor_date(reference_date,unit = "week",week_start = 1)) |> 
  summarise(.by = "week",obs = n()) |> tail(n = ncsize) |> 
  mutate(id = ncsize - row_number(),
    logn3 = if_else(id <= 2,log(obs),0),
         logn2 = if_else(id <= 1,log(obs),0),
         logn1 = if_else(id == 0,log(obs),0),
         holiday = if_else((week %in% holidays$week) & (id <= 1),1,0),
         xmas = if_else((week %in% holidays$week[holidays$xmas==1]) & (id <= 1),1,0),
         nyear = if_else((week %in% holidays$week[holidays$nyear==1]) & (id <= 1),1,0)
  )

obs <- obsdata$obs

for(k in 1:(ncsize - 1)) {
  ls <- sapply(1:nrow(obs),function(el) if_else(datalogistic$id[el]==k,1,0))
  assign(str_c("id",k),ls)
  eval(parse(text = str_c("obsdata <- obsdata |> 
                          mutate(id",k," = id",k,")")))
}


full <- data |> 
  filter(reference_date <= recentRef) |>
  mutate(week = floor_date(reference_date,unit = "week",week_start = 1)) |> 
  summarise(.by = "week",obs = n()) |> tail(n = ncsize) |> pull(obs)

###################################################################################################
###################################################################################################
### covariate matrix observed data
row <- obsdata[1,]

Xobs <- data.frame(row$logn1,row$logn2,row$logn3,row$holiday,row$xmas,row$nyear,row$id1,row$id2,row$id3,row$id4,row$id5,row$id6,row$id7,row$id8,row$id9)

xobsname <- colnames(Xobs) |> str_sub(5,10)
colnames(Xobs) <- xobsname

for(k in 2:ncsize) {
  dfrow <- data.frame(obsdata[k,4:18])
  colnames(dfrow) <- xobsname
  Xobs <- Xobs |> 
    add_row(dfrow)
}

Xobs <- Xobs |> 
  mutate(intcpt = 1, .before = "logn1")
###################################################################################################
###################################################################################################

lm1 <- matrix(extract_fit,ncol = 16,nrow = 4000) %*% matrix(Xobs[1,] |> as.numeric(),ncol = 1) |> as.vector()

extract_fit1 <- tibble(p10 = lm1)

for (k in 2:ncsize) {
  lmk <- matrix(extract_fit,ncol = 16,nrow = 4000) %*% matrix(Xobs[k,] |> as.numeric(),ncol = 1) |> as.vector()
  eval(parse(text = str_c("extract_fit1 <- extract_fit1 |> 
                          mutate(p",ncsize + 1 - k," =  lmk)")))
}
  
extract_fit1 <- extract_fit1 |> 
  mutate(across(everything(), \(x) exp(x)/(1 + exp(x))))

NC <- f_N_arr(obs,extract_fit1)

nc_md <- sapply(1:ncol(NC), function(k) median(NC[,k]))
nc_ll <- sapply(1:ncol(NC), function(k) round(quantile(NC[,k],probs = .025))) |> as.vector()
nc_ul <- sapply(1:ncol(NC), function(k) round(quantile(NC[,k],probs = .975))) |> as.vector()

ll <- list("dates" = dates,"median" = nc_md,"ll" = nc_ll,"ul" = nc_ul,"obs" = obs,"full" = full) |> as_tibble()


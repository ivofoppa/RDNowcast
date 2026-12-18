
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
    mutate(id = ncsize - row_number())
  
  if(!exists("datalogistic")) {
    datalogistic <- datatemp
  } else {
    datalogistic <- datalogistic |> 
      add_row(datatemp)
  }
}

datalogistic <- datalogistic |> as.data.frame() |> 
  mutate(logn2 = if_else(id <= 2,log(obs),0),
         logn1 = if_else(id <= 1,log(obs),0))

logitmod <- glm(formula = cbind(obs,full - obs) ~ factor(id) + logn2 + logn1, family = binomial(), data = datalogistic)

coeffvec <- logitmod$coefficients |> as.vector()

obs <- data |> 
  filter(reference_date <= recentRef,report_date < dateAnal) |> 
  mutate(week = floor_date(reference_date,unit = "week",week_start = 1)) |> 
  summarize(.by = "week", n = n()) |> tail(n = ncsize) |> pull(n)

p <- data.frame("obs" = obs, "id" = 9:0) |> 
  mutate(logn2 = if_else(id <= 2,log(obs),0),
         logn1 = if_else(id <= 1,log(obs),0),
         idcoeff = if_else(id>0, coeffvec[id + 1],0),
         mod = coeffvec[1] + idcoeff + logn1*coeffvec[12] + logn2*coeffvec[11],
         p = exp(mod)/(1 + exp(mod))) |> pull(p)

full <- data |> 
  filter(reference_date <= recentRef) |> 
  mutate(week = floor_date(reference_date,unit = "week",week_start = 1)) |> 
  summarize(.by = "week", n = n()) |> tail(n = ncsize) |> pull(n)

cbind(obs,round(obs/p),full)

###################################################################################################

logitmodbase <- glm(formula = cbind(obs,full - obs) ~ factor(id), family = binomial(), data = datalogistic)

coeffvecbase <- logitmodbase$coefficients |> as.vector()

pbase <- data.frame("obs" = obs, "id" = 9:0) |> 
  mutate(idcoeff = if_else(id>0, coeffvecbase[id + 1],0),
         mod = coeffvecbase[1] + idcoeff,
         p = exp(mod)/(1 + exp(mod))) |> pull(p)

cbind(obs,round(obs/pbase),full)
###################################################################################################
### Weihnachtszeit

holidays <- lares::holidays(countries = "Germany",years = c(2023:2026)) |> 
  mutate(wd = wday(holiday),week = floor_date(holiday,unit = "week",week_start = 1),
         xmas = if_else(str_detect(holiday_name, pattern ="ristmas") | str_detect(holiday_name, pattern ="Steph") | str_detect(holiday_name, pattern ="New"),1,0)) |> 
  filter(national==TRUE,wd %in% 2:6) |> 
  select(date = holiday,holiday_name,week,xmas)


dateAnal <- "2026-01-01" |> as.Date() 
recentdiff <- 4
recentRef <- dateAnal - recentdiff
ncsize <- 10

seqdates <- seq.Date(as.Date("2023-07-20"), dateAnal - 20*7,by = "week")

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
    mutate(id = ncsize - row_number())
  
  if(!exists("datalogistic")) {
    datalogistic <- datatemp
  } else {
    datalogistic <- datalogistic |> 
      add_row(datatemp)
  }
}

datalogistic <- datalogistic |> as.data.frame() |> 
  rowwise() |> 
  mutate(logn2 = if_else(id <= 2,log(obs),0),
         logn1 = if_else(id <= 1,log(obs),0),
         hol = if_else((week - 7) %in% holidays$week,1,0),
         xmas0 = ifelse(sum(holidays$xmas[holidays$week==week])>=1,1,0),
         xmas1 = ifelse(sum(holidays$xmas[holidays$week==(week - 7)])>=1,1,0),
         xmas2 = ifelse(sum(holidays$xmas[holidays$week==(week + 7)])>=1,1,0),
         twohol0 = ifelse(length(holidays$week[holidays$week==week])==2,1,0),
         twohol1 = ifelse(length(holidays$week[holidays$week==(week - 7)])==2,1,0))

# logitmod <- glm(formula = cbind(obs,full - obs) ~ factor(id) + logn2 + logn1 + xmas01 + xmas02 + xmas11 + xmas12 + twohol0 + twohol1, family = binomial(), data = datalogistic)
logitmod <- glm(formula = cbind(obs,full - obs) ~ factor(id) + logn2 + logn1 + xmas0 + xmas1 + xmas2, family = binomial(), data = datalogistic)
# summary(logitmod)
coeffvec <- logitmod$coefficients |> as.vector()

obsdata0 <- data |> 
  filter(reference_date <= recentRef,report_date < dateAnal) |> 
  mutate(week = floor_date(reference_date,unit = "week",week_start = 1)) |> 
  summarize(.by = "week", obs = n()) |> tail(n = ncsize) |> 
  mutate(id = ncsize-row_number())

obs <- obsdata |> pull(obs)

obsdata <- obsdata0 |> 
  rowwise() |> 
  mutate(logn2 = if_else(id <= 2,log(obs),0),
         logn1 = if_else(id <= 1,log(obs),0),
         hol = if_else((week - 7) %in% holidays$week,1,0),
         xmas0 = ifelse(sum(holidays$xmas[holidays$week==week])>=1,1,0),
         xmas1 = ifelse(sum(holidays$xmas[holidays$week==(week - 7)])>=1,1,0),
         xmas2 = ifelse(sum(holidays$xmas[holidays$week==(week + 7)])>=1,1,0),
         twohol0 = ifelse(length(holidays$week[holidays$week==week])==2,1,0),
         twohol1 = ifelse(length(holidays$week[holidays$week==(week - 7)])==2,1,0)) |> 
         mutate(idcoeff = if_else(id>0, coeffvec[id + 1],0),
         mod = coeffvec[1] + idcoeff + logn1*coeffvec[12] + logn2*coeffvec[11] + xmas0*coeffvec[13] + xmas1*coeffvec[14] + xmas2*coeffvec[15],
         p = exp(mod)/(1 + exp(mod)))

p <- obsdata |> pull(p)

full <- data |> 
  filter(reference_date <= recentRef) |> 
  mutate(week = floor_date(reference_date,unit = "week",week_start = 1)) |> 
  summarize(.by = "week", n = n()) |> tail(n = ncsize) |> pull(n)

cbind(obs,round(obs/p),full)

seqdates <- seq.Date(dateAnal - 364 - 7, dateAnal - 364 + 7,by = "week")
ncdates <- NCdates_create(data, dateAnal = dateAnal,NCdatesProp = seqdates)

NC <- RDNowcast(data = data, dateAnal = dateAnal, recentRef = recentRef, NCdates = ncdates)

###################################################################################################

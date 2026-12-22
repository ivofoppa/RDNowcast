
# pacman::p_load(dplyr,tidyr,ggplot2,Rcpp,lubridate,stringr)

# library(RDNowcast)

data <- RDdata 

# dateAnal <- "2026-07-09" |> as.Date()
dateAnal <- "2026-01-01" |> as.Date()
recentdiff <- 4
recentRef <- dateAnal - recentdiff
ncsize <- 10

seqdates <- seq.Date(dateAnal - 364 -(52 + 25)*7,dateAnal - 364 + 25*7,by = "week")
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
  mutate(logn2 = if_else(id <= 1,log(obs),0),
         logn1 = if_else(id == 0,log(obs),0),
         holiday = if_else(((week - 7) %in% holidays$week) & (id==0),1,0),
         xmas = if_else(((week - 7) %in% holidays$week[holidays$xmas==1]) & (id==0),1,0),
         nyear = if_else(((week - 7) %in% holidays$week[holidays$nyear==1]) & (id==0),1,0)
  )

for(k in 1:(ncsize - 1)) {
  ls <- sapply(1:nrow(datalogistic),function(el) if_else(datalogistic$id[el]==k,1,0))
  eval(parse(text = str_c("datalogistic <- datalogistic |> 
                          mutate(id",k," = ls)")))
}

dates <- seq.Date(week_start - (ncsize -1)*7,week_start, by = "week")
###################################################################################################
###################################################################################################
logitmod <- glm(formula = cbind(obs,full - obs) ~ logn1 + logn2 + holiday + xmas + nyear + id1 + id2 + id3 +
                  id4 + id5 + id6 + id7 + id8 + id9, family = binomial(), data = datalogistic)

coeffvec <- logitmod$coefficients |> as.vector() |> matrix(ncol = 1)

obsdata <- data |> 
  filter(report_date < dateAnal, reference_date <= recentRef) |>
  mutate(week = floor_date(reference_date,unit = "week",week_start = 1)) |> 
  summarise(.by = "week",obs = n()) |> tail(n = ncsize) |> 
  mutate(id = ncsize - row_number(),
         logn2 = if_else(id <= 1,log(obs),0),
         logn1 = if_else(id == 0,log(obs),0),
         holiday = if_else(((week - 7) %in% holidays$week) & (id==0),1,0),
         xmas = if_else(((week - 7) %in% holidays$week[holidays$xmas==1]) & (id==0),1,0),
         nyear = if_else(((week - 7) %in% holidays$week[holidays$nyear==1]) & (id==0),1,0)
  )

for(k in 1:(ncsize - 1)) {
  ls <- sapply(1:nrow(obsdata),function(el) if_else(obsdata$id[el]==k,1,0))
  eval(parse(text = str_c("obsdata <- obsdata |> 
                          mutate(id",k," = ls)")))
}

obs <- obsdata$obs

row <- obsdata[1,]

Xobs <- data.frame(row$logn1,row$logn2,row$holiday,row$xmas,row$nyear,row$id1,row$id2,row$id3,row$id4,row$id5,row$id6,row$id7,row$id8,row$id9)

xobsname <- colnames(Xobs) |> str_sub(5,15)
colnames(Xobs) <- xobsname

for(k in 2:ncsize) {
  dfrow <- data.frame(obsdata[k,4:17])
  colnames(dfrow) <- xobsname
  Xobs <- Xobs |> 
    add_row(dfrow)
}

Xobs <- Xobs |> 
  mutate(intcpt = 1, .before = "logn1") |> data.matrix()

p <- Xobs %*% coeffvec |> as.vector() |> (\(x) exp(x)/(1 + exp(x)))()

######## checking fit

row <- datalogistic[1,]

X <- data.frame(row$logn1,row$logn2,row$holiday,row$xmas,row$nyear,row$id1,row$id2,row$id3,row$id4,row$id5,row$id6,row$id7,row$id8,row$id9)

Xname <- colnames(X) |> str_sub(5,15)
colnames(X) <- Xname

for(k in 2:nrow(datalogistic)) {
  dfrow <- data.frame(datalogistic[k,5:18])
  colnames(dfrow) <- Xname
  X <- X |> 
    add_row(dfrow)
}

X <- X |> 
  mutate(intcpt = 1, .before = "logn1") |> data.matrix()

pfit <- X %*% coeffvec |> as.vector() |> (\(x) exp(x)/(1 + exp(x)))()
datalogistic <- datalogistic |> 
  mutate(pfit = pfit, pest = obs/full)

ggplot(data = (datalogistic |> filter(id1==1)),aes(x = week,y = pest)) +
  geom_col() +
geom_line(aes(y=pfit,colour = "red"))

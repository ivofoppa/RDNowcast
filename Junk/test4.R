
# pacman::p_load(dplyr,tidyr,ggplot2,Rcpp,lubridate,stringr)

# library(RDNowcast)

data <- RDdata 

dateAnal <- "2026-07-09" |> as.Date()
recentRef <- dateAnal - 1



############### Basisfunction

NCprobs2 <- LawlessNowcastProbsDayBase(data, recentRef = recentRef, maxdelay = maxdelay,nsamples = 1000,dataLen = 49)

obs <- data |> 
  filter(reference_date <=recentRef,report_date <=recentRef) |> 
  summarise(.by = "reference_date", obs = n()) |> 
  tail(n = ncol(NCprob)) |> pull(obs)

NC <- f_N_arr(obs,NCprobs2) |> as_tibble(.name_repair = "minimal")


#### wöchentlich

colnames(NC) <- str_c("V",1:(maxdelay + 1))

NCagg <- NC |> as.data.frame() %>% 
  mutate(W1 = rowSums(.[1:7]),
         W2 = rowSums(.[8:14]),
         W3 = rowSums(.[15:21]),
         W4 = rowSums(.[22:28]),
         W5 = rowSums(.[29:35]),
         W6 = rowSums(.[36:38])) |> 
  select(num_range("W",1:6))

ci <- sapply(1:5, function(k) stats::quantile(NCagg[,k], probs = c(.5,.025,.975))) |> t() |> as_tibble()

full <- data |> 
  mutate(week = floor_date(reference_date,unit = "week",week_start = 1)) |> 
  filter(reference_date <=(recentRef-3)) |> 
  summarise(.by = "week", full = n()) |> 
  tail(n = 5) |> pull(full)


#### RDNowcast
data <- RDdata

seqdates <- seq.Date(dateAnal - 4*7,dateAnal + 4*7,by = "week")
ncdates <- NCdates_create(data, dateAnal = dateAnal,NCdatesProp = seqdates)

NCprobs3 <- RDNowcastProbs(data, dateAnal = dateAnal,recentRef = dateAnal - 4, nsamples = 10000,
                           NCdates = ncdates,NCsize = 10,unit = "week")

RDNC <- RDNowcast(data, dateAnal = dateAnal,recentRef = dateAnal - 4, nsamples = 10000,
                  NCdates = ncdates,NCsize = 10,unit = "week") |> 
  
  full3 <- data |> 
  filter(reference_date<=dateAnal-4) |> 
  mutate(week = floor_date(reference_date,unit = "week",week_start = 1)) |> 
  summarise(.by = "week", full = n()) |> 
  tail(n = ncol(RDNC)) |> pull(full)

RDNC |> mutate(full = full3)


obs3 <- data |> 
  filter(reference_date <=(dateAnal - 4),report_date < dateAnal) |> 
  mutate(week = floor_date(reference_date,unit = "week",week_start = 1)) |> 
  summarise(.by = "week", obs = n()) |> 
  tail(n = ncol(NCprobs3)) |> pull(obs)

full3 <- data |> 
  filter(reference_date <=recentRef) |> 
  mutate(week = floor_date(reference_date,unit = "week",week_start = 1)) |> 
  summarise(.by = "week", obs = n()) |> 
  tail(n = ncol(NCprobs3)) |> pull(obs)

NC3 <- f_N_arr(obs3,NCprobs3) |> as.data.frame()
### RDNowcast day
NCprobs3d <- RDNowcastProbs(data, dateAnal = dateAnal,recentRef = dateAnal - 4, nsamples = 10000,
                           NCdates = ncdates,NCsize = 70,unit = "day")

obs3 <- data |> 
  filter(reference_date <=(dateAnal - 4),report_date < dateAnal) |> 
  summarise(.by = "reference_date", obs = n()) |> 
  tail(n = ncol(NCprobs3d)) |> pull(obs)

NCd0 <- f_N_arr(obs3,NCprobs3d) |> as.data.frame() %>% 
  mutate(W1 = rowSums(.[1:7]),
         W2 = rowSums(.[8:14]),
         W3 = rowSums(.[15:21]),
         W4 = rowSums(.[22:28]),
         W5 = rowSums(.[29:35]),
         W6 = rowSums(.[36:42]),
         W7 = rowSums(.[43:49]),
         W8 = rowSums(.[50:56]),
         W9 = rowSums(.[57:63]),
         W10 = rowSums(.[64:70])) |> 
  select(num_range("W",1:10))


full3d <- data |> 
  filter(reference_date <=dateAnal -4) |> 
  mutate(week = floor_date(reference_date,unit = "week",week_start = 1)) |>
  summarise(.by = "week", obs = n()) |> 
  tail(n = ncol(NCd0)) |> pull(obs)

NCd <- sapply(1:10,function(w) quantile(NCd0[,w],probs = c(0.5,.025,.975))) |> t() |> 
  as.data.frame() |> 
  mutate(across(everything(),\(x) round(x)),
         full = full3d,div = (`50%` - full),div2 = (`50%` - full)**2)

##week
full3d <- data |> 
  filter(reference_date <=dateAnal -4) |> 
  mutate(week = floor_date(reference_date,unit = "week",week_start = 1)) |>
  summarise(.by = "week", obs = n()) |> 
  tail(n = ncol(NCd0)) |> pull(obs)

NCw <- RDNowcast(data, dateAnal = dateAnal,recentRef = dateAnal - 4, nsamples = 10000,
                 NCdates = ncdates,NCsize = 10,unit = "week") |> 
  mutate(across(everything(),\(x) round(x)),
         full = full3d, div = (median - full), div2 = (median - full)**2)

NCd$div2 |> sum()
NCw$div2 |> sum()


RDNC |> mutate(full = full3)


obs3 <- data |> 
  filter(reference_date <=(dateAnal - 4),report_date < dateAnal) |> 
  mutate(week = floor_date(reference_date,unit = "week",week_start = 1)) |> 
  summarise(.by = "week", obs = n()) |> 
  tail(n = ncol(NCprobs3)) |> pull(obs)

full3 <- data |> 
  filter(reference_date <=recentRef) |> 
  mutate(week = floor_date(reference_date,unit = "week",week_start = 1)) |> 
  summarise(.by = "week", obs = n()) |> 
  tail(n = ncol(NCprobs3)) |> pull(obs)

NC3 <- f_N_arr(obs3,NCprobs3) |> as.data.frame()
###################################################################################################
#### Lawless daily
maxdelay <- 70 + 2

NCprobsll <- LawlessNowcastProbsDay(data, recentRef = recentRef, maxdelay = maxdelay,nsamples = 1000,dataLen = 150)

obs <- data |> 
  filter(reference_date <=recentRef,report_date <=recentRef) |> 
  summarise(.by = "reference_date", obs = n()) |> 
  tail(n = ncol(NCprobs1)) |> pull(obs)

NCll <- f_N_arr(obs,NCprobsll) |> as_tibble(.name_repair = "minimal")

NClld0 <- f_N_arr(obs,NCprobsll) |> as.data.frame() %>% 
  mutate(W1 = rowSums(.[1:7]),
         W2 = rowSums(.[8:14]),
         W3 = rowSums(.[15:21]),
         W4 = rowSums(.[22:28]),
         W5 = rowSums(.[29:35]),
         W6 = rowSums(.[36:42]),
         W7 = rowSums(.[43:49]),
         W8 = rowSums(.[50:56]),
         W9 = rowSums(.[57:63]),
         W10 = rowSums(.[64:70])) |> 
  select(num_range("W",1:10))


full3d <- data |> 
  filter(reference_date <=dateAnal -4) |> 
  mutate(week = floor_date(reference_date,unit = "week",week_start = 1)) |>
  summarise(.by = "week", obs = n()) |> 
  tail(n = ncol(NCd0)) |> pull(obs)

NClld <- sapply(1:10,function(w) quantile(NClld0[,w],probs = c(0.5,.025,.975))) |> t() |> 
  as.data.frame() |> 
  mutate(across(everything(),\(x) round(x)),
         full = full3d,div = (`50%` - full),div2 = (`50%` - full)**2)





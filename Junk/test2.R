
# pacman::p_load(dplyr,tidyr,ggplot2,Rcpp,lubridate,stringr)

# library(RDNowcast)

data <- RDdata 

dateAnal <- "2026-07-09" |> as.Date()
recentRef <- dateAnal - 1


maxdelay <- 35 + 2

NCprobs <- LawlessNowcastProbsDay(data, recentRef = recentRef, maxdelay = maxdelay,nsamples = 1000,dataLen = 49)

obs <- data |> 
  filter(reference_date <=recentRef,report_date <=recentRef) |> 
  summarise(.by = "reference_date", obs = n()) |> 
  tail(n = ncol(NCprob)) |> pull(obs)

NC <- f_N_arr(obs,NCprobs) |> as_tibble(.name_repair = "minimal")

colnames(NC) <- str_c("V",1:(maxdelay + 1))

NCagg <- NC %>% 
  mutate(sum = rowSums(num_range("V",1:7)))
  
full <- data |> 
  filter(reference_date <=recentRef) |> 
  summarise(.by = "reference_date", full = n()) |> 
  tail(n = maxdelay + 1) |> pull(full)

dates <- data |> 
  filter(reference_date <=recentRef) |> select(reference_date) |> distinct() |> 
  tail(n = maxdelay + 1) |> pull(reference_date)

ll

NC <- f_N_arr(obs,ls)

ls2 |> left_join(full, by = "week")

dateseq <- seq.Date(dateAnal - 4*7,dateAnal + 4*7,by="week")
ncdates <- NCdates_create(data,dateAnal = dateAnal,NCdatesProp = dateseq)

ls2 <- RDNowcast(data = data, dateAnal = dateAnal,NCdates = ncdates)

full <- data |> mutate(week = floor_date(reference_date, unit = "week",week_start = 1)) |> 
  filter(reference_date< (dateAnal - 3)) |> 
  summarise(.by = "week", full = n()) |> 
  tail(n = 10)

ls2 |> left_join(full, by = "week")


ls3 <- LawlessNowcastProbs(data, maxdelay = 25,dateAnal = dateAnal,nsamples = 100)

ls4 <- RDNowcast(data = data,dateAnal = dateAnal,recentRef = dateAnal -4)
analysedata <- data |> ### die "simulierten" Analysedata (nach gewählter zeitl. Perspektive)
  group_by(reference_date) |>
  summarize(n = n()) |> ungroup() |>
  slice_tail(n = NCsize)

ls2 <- f_N_arr(analysedata$n,ls) 

ls <- Nowcast(data, dateAnal = datean,unit = "week")

dateseq <- seq.Date(datean - dtecomp - mult*(NCsize - 1),length.out = NCsize,by=unit)

ls1 <- sapply(1:NCsize, function(d) quantile(ls[,d],probs = probs)) |> t() |> as.data.frame() |> 
  mutate(date=dateseq) |> select(4,1,2,3)

# unit <- "week"; NCsize <- 10

NC <- NowcastProcessed(data,dateAnal = datean,NCsize = NCsize,unit = unit)
NC <- NowcastProcessed(data,NCsize = NCsize,unit = unit)
# NC <- NowcastProcessed(data,NCperiods = 52)

echtdaten <- data |> ### die "simulierten" Analysedata (nach gewählter zeitl. Perspektive)
  filter(reference_date<(datean)) |>
  group_by(reference_date) |>
  summarize(n = n()) |> ungroup() |>
  slice_tail(n = NCsize)

NC1 <- NC |> mutate(echt = echtdaten$n,
                    n = analysedata$n) |> rename(est = '50%')

analysedata <- data |> ### die "simulierten" Analysedata (nach gewählter zeitl. Perspektive)
  mutate(week = floor_date(reference_date,week_start = 1,unit = "weeks")) |> 
  filter(reference_date<(datean-3)) |>
  group_by(week) |>
  summarize(n = n()) |> ungroup() |>
  slice_tail(n = NCsize)

NC1 <- NC |> 
  mutate(truth = analysedata$n)

library(Rcpp)

sourceCpp("~/Projects/GitHub/RDNowcast/Junk/test3.cpp")

Test3(data = data)

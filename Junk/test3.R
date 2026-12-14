pvec <- NULL
data <- RDdata |> 
  filter(year(reference_date)==2026 )

for(k in 1:26) {
  prod <- 1
  for(l in (k+1):27) {
    prod <- prod*(1 - ls1[l])
  }
  pvec[k] <- prod
}

obs <- data |> filter(reference_date <= recentRef,report_date <= recentRef) |>
  summarize(.by = "reference_date", n = n()) |> 
  tail(n = 26) |> pull(n)

full <- data |> filter(reference_date <= recentRef) |>
  summarize(.by = "reference_date", n = n()) |> 
  tail(n = 26) |> pull(n)

est <- f_N_arr(obs,ls)

est[,24] |> quantile(probs = c(0.5,.025,.975))

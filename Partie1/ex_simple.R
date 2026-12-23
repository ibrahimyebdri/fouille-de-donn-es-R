# ============================================================
# Electricity consumption analysis
# Data file: consommation_electrique_100_lignes.csv
# ============================================================

# 1. Import the data
consommation <- read.csv(
  "consommation_electrique_100_lignes.csv",
  stringsAsFactors = FALSE
)

# 2. Explore the data
head(consommation)
str(consommation)
summary(consommation)

# 3. Check for missing data
colSums(is.na(consommation))

# 4. Calculate total and average consumption
consommation_totale <- sum(consommation$consumption_kwh, na.rm = TRUE)
consommation_moyenne <- mean(consommation$consumption_kwh, na.rm = TRUE)

cat("Total consumption:", round(consommation_totale, 2), "kWh\n")
cat("Average daily consumption:", round(consommation_moyenne, 2), "kWh\n")

# 5. Calculate the estimated total cost
cout_total <- sum(consommation$estimated_cost_dzd, na.rm = TRUE)
cat("Estimated total cost:", round(cout_total, 2), "DZD\n")

# 6. Compare consumption by day type
bilan_jours <- aggregate(
  consumption_kwh ~ day_type,
  data = consommation,
  FUN = mean
)
bilan_jours$consumption_kwh <- round(bilan_jours$consumption_kwh, 2)
print(bilan_jours)

# 7. Calculate average monthly consumption
consommation$date <- as.Date(consommation$date)
consommation$mois <- format(consommation$date, "%Y-%m")

bilan_mois <- aggregate(
  consumption_kwh ~ mois,
  data = consommation,
  FUN = mean
)
bilan_mois$consumption_kwh <- round(bilan_mois$consumption_kwh, 2)
print(bilan_mois)

# 8. Plot daily consumption over time
plot(
  consommation$date,
  consommation$consumption_kwh,
  type = "l",
  col = "#157A6E",
  lwd = 2,
  main = "Electricity consumption over time",
  xlab = "Date",
  ylab = "Consumption (kWh)"
)

# 9. Plot average consumption by day type
barplot(
  bilan_jours$consumption_kwh,
  names.arg = bilan_jours$day_type,
  col = c("#142238", "#C4A35A"),
  main = "Average consumption by day type",
  xlab = "Day type",
  ylab = "Average consumption (kWh)"
)

# 10. Plot the electricity consumption histogram
hist(
  consommation$consumption_kwh,
  breaks = 10,
  col = "#157A6E",
  border = "white",
  main = "Electricity consumption distribution",
  xlab = "Daily consumption (kWh)",
  ylab = "Frequency"
)


# 11. Display the day with the highest consumption
indice_max <- which.max(consommation$consumption_kwh)
jour_max <- consommation[indice_max, ]
print(jour_max)

# 12. Save the summary tables
write.csv(bilan_jours, "bilan_consommation_par_type_jour.csv", row.names = FALSE)
write.csv(bilan_mois, "bilan_consommation_par_mois.csv", row.names = FALSE)

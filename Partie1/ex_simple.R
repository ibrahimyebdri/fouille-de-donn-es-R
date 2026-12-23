# ============================================================
# Analyse de la consommation electrique
# Fichier de donnees : consommation_electrique_100_lignes.csv
# ============================================================

# 1. Importer les donnees
consommation <- read.csv(
  "consommation_electrique_100_lignes.csv",
  stringsAsFactors = FALSE
)

# 2. Explorer les donnees
head(consommation)
str(consommation)
summary(consommation)

# 3. Verifier les donnees manquantes
colSums(is.na(consommation))

# 4. Calculer la consommation totale et moyenne
consommation_totale <- sum(consommation$consumption_kwh, na.rm = TRUE)
consommation_moyenne <- mean(consommation$consumption_kwh, na.rm = TRUE)

cat("Total consumption:", round(consommation_totale, 2), "kWh\n")
cat("Average daily consumption:", round(consommation_moyenne, 2), "kWh\n")

# 5. Calculer le cout total estime
cout_total <- sum(consommation$estimated_cost_dzd, na.rm = TRUE)
cat("Estimated total cost:", round(cout_total, 2), "DZD\n")

# 6. Comparer la consommation selon le type de jour
bilan_jours <- aggregate(
  consumption_kwh ~ day_type,
  data = consommation,
  FUN = mean
)
bilan_jours$consumption_kwh <- round(bilan_jours$consumption_kwh, 2)
print(bilan_jours)

# 7. Calculer la consommation moyenne par mois
consommation$date <- as.Date(consommation$date)
consommation$mois <- format(consommation$date, "%Y-%m")

bilan_mois <- aggregate(
  consumption_kwh ~ mois,
  data = consommation,
  FUN = mean
)
bilan_mois$consumption_kwh <- round(bilan_mois$consumption_kwh, 2)
print(bilan_mois)

# 8. Graphique de l'evolution journaliere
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

# 9. Graphique de la consommation moyenne par type de jour
barplot(
  bilan_jours$consumption_kwh,
  names.arg = bilan_jours$day_type,
  col = c("#142238", "#C4A35A"),
  main = "Average consumption by day type",
  xlab = "Day type",
  ylab = "Average consumption (kWh)"
)

# 10. Histogramme de la consommation electrique
hist(
  consommation$consumption_kwh,
  breaks = 10,
  col = "#157A6E",
  border = "white",
  main = "Electricity consumption distribution",
  xlab = "Daily consumption (kWh)",
  ylab = "Frequency"
)


# 11. Afficher la journee de consommation maximale
indice_max <- which.max(consommation$consumption_kwh)
jour_max <- consommation[indice_max, ]
print(jour_max)

# 12. Enregistrer les tableaux de synthese
write.csv(bilan_jours, "bilan_consommation_par_type_jour.csv", row.names = FALSE)
write.csv(bilan_mois, "bilan_consommation_par_mois.csv", row.names = FALSE)

# ==============================================================================
# Projet : Prévision du prix international du cacao (Données FRED / FMI)
# Auteur : Emeric Dibé (Statistiques et Économie Appliquée)
# ==============================================================================

# 1. Chargement des packages
if (!require("forecast")) install.packages("forecast")
if (!require("tseries")) install.packages("tseries")
if (!require("ggplot2")) install.packages("ggplot2")

library(forecast)
library(tseries)
library(ggplot2)

# 2. Importation des vraies données FRED
donnees <- read.csv("data/prix_cacao.csv", stringsAsFactors = FALSE)

# Renommage propre des colonnes (Date et Prix)
colnames(donnees) <- c("date", "prix")
donnees$date <- as.Date(donnees$date)
donnees$prix <- as.numeric(donnees$prix)

# Suppression des éventuelles valeurs manquantes
donnees <- na.omit(donnees)

# Création de la série temporelle mensuelle (frequency = 12)
annee_debut <- as.numeric(format(min(donnees$date), "%Y"))
mois_debut  <- as.numeric(format(min(donnees$date), "%m"))
prix_ts <- ts(donnees$prix, start = c(annee_debut, mois_debut), frequency = 12)

cat("Période chargée :", format(min(donnees$date), "%Y-%m"), "à", format(max(donnees$date), "%Y-%m"), "\n")
cat("Nombre d'observations :", length(prix_ts), "\n")

# 3. Exploration visuelle et sauvegarde
png("outputs/01_evolution_prix_cacao.png", width = 900, height = 500)
autoplot(prix_ts) +
  ggtitle("Évolution mensuelle du prix international du cacao (FRED / FMI)") +
  xlab("Année") + ylab("Prix (USD / tonne)") +
  theme_minimal()
dev.off()

# 4. Test de stationnarité (Dickey-Fuller Augmenté - ADF)
cat("\n--- Test de Dickey-Fuller Augmenté (ADF) ---\n")
print(adf.test(prix_ts))

# 5. Estimation automatique du meilleur modèle SARIMA
modele_sarima <- auto.arima(prix_ts, seasonal = TRUE, stepwise = FALSE, approximation = FALSE)
cat("\n--- Résumé du modèle sélectionné ---\n")
print(summary(modele_sarima))

# 6. Prévision sur les 12 prochains mois
previsions <- forecast(modele_sarima, h = 12)
print(previsions)

# Sauvegarde du graphique de prévision
png("outputs/02_previsions_sarima_12mois.png", width = 900, height = 500)
autoplot(previsions) +
  ggtitle("Prévision du prix international du cacao à 12 mois (SARIMA)") +
  xlab("Année") + ylab("Prix prévu (USD / tonne)") +
  theme_minimal()
dev.off()

# Sauvegarde des prévisions en CSV (prêt pour Power BI !)
df_prev <- data.frame(
  Horizon = 1:12,
  Prevision = round(as.numeric(previsions$mean), 2),
  Borne_Inf_95 = round(as.numeric(previsions$lower[, 2]), 2),
  Borne_Sup_95 = round(as.numeric(previsions$upper[, 2]), 2)
)
write.csv(df_prev, "outputs/previsions_cacao_12mois.csv", row.names = FALSE)

cat("\nTerminé ! Graphiques et prévisions sauvegardés dans 'outputs/'.\n")


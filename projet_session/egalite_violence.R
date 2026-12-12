# ---- Packages ----
library(modelsummary)  # tableau de régression
library(ggplot2)       # graphique

# ---- Données ----
df <- read.csv("C:/Users/arond/arondeau2511.github.io/travail_session/data.csv")
df[df == -11111] <- NA                       # -11111 = valeur manquante
df$log_pib <- log(df$wdi_gdpcapcon2015)      # PIB/hab. en log

# Même échantillon pour les deux modèles
d <- na.omit(df[, c("v2caviol", "v2x_egal", "log_pib")])

# ---- Modèles linéaires ----
m1 <- lm(v2caviol ~ v2x_egal,           data = d)
m2 <- lm(v2caviol ~ v2x_egal + log_pib, data = d)

# ---- Tableau de régression ----
modelsummary(
  list("Modèle 1" = m1, "Modèle 2 (+ PIB)" = m2),
  stars       = TRUE,
  statistic   = "({std.error})",
  coef_rename = c("v2x_egal"    = "Égalitarisme (V-Dem)",
                  "log_pib"     = "PIB/hab. (log, 2015)",
                  "(Intercept)" = "Constante"),
  gof_map     = c("nobs", "r.squared", "adj.r.squared"),
  title       = "Régressions linéaires : violence politique (V-Dem, échelle continue)",
  notes       = "Coefficients MCO; erreurs-types entre parenthèses.",
  output      = "tableau_regression.html"   # ou .docx / .png
)

# ---- Graphique 1 : droite de régression (modèle 1) ----
nd1 <- data.frame(v2x_egal = seq(min(d$v2x_egal), max(d$v2x_egal), length.out = 100))
nd1 <- cbind(nd1, predict(m1, nd1, interval = "confidence"))

p1 <- ggplot() +
  geom_point(data = d, aes(v2x_egal, v2caviol),
             alpha = 0.5, colour = "#5FA4D9", size = 2) +
  geom_ribbon(data = nd1, aes(v2x_egal, ymin = lwr, ymax = upr),
              fill = "firebrick", alpha = 0.2) +
  geom_line(data = nd1, aes(v2x_egal, fit), colour = "firebrick", linewidth = 1.2) +
  labs(title = "Égalitarisme et violence politique",
       subtitle = "Droite prédite (modèle 1) et IC à 95 %",
       x = "Égalitarisme", y = "Violence politique (échelle continue)") +
  theme_minimal(base_size = 13)

p1
ggsave("graphique_1.png", p1, width = 8, height = 5, dpi = 300)

# ---- Graphique 2 : droite de régression (modèle 2, PIB à la moyenne) ----
nd2 <- data.frame(v2x_egal = seq(min(d$v2x_egal), max(d$v2x_egal), length.out = 100),
                  log_pib  = mean(d$log_pib))
nd2 <- cbind(nd2, predict(m2, nd2, interval = "confidence"))

p2 <- ggplot() +
  geom_point(data = d, aes(v2x_egal, v2caviol),
             alpha = 0.5, colour = "#5FA4D9", size = 2) +
  geom_ribbon(data = nd2, aes(v2x_egal, ymin = lwr, ymax = upr),
              fill = "firebrick", alpha = 0.2) +
  geom_line(data = nd2, aes(v2x_egal, fit), colour = "firebrick", linewidth = 1.2) +
  labs(title = "Égalitarisme et violence politique",
       subtitle = "Droite prédite (modèle 2, PIB à la moyenne) et IC à 95 %",
       x = "Égalitarisme", y = "Violence politique (échelle continue)") +
  theme_minimal(base_size = 13)

p2
ggsave("graphique_2.png", p2, width = 8, height = 5, dpi = 300)
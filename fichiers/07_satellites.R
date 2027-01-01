# Satellites de Cannes à Cap Canaveral : place dans la soute, puis risque d’ouragan
# Calculs détaillés dans thales.xlsx
library(ggplot2)

# Coupe à l'échelle : soute de l'Antonov 124 (6,4 x 4,4 m) et conteneur Spacebus Neo (5,4 x 4,2 m)
ggplot() +
  annotate("rect", xmin = 0, xmax = 6.4, ymin = 0, ymax = 4.4, fill = "#F6F3EC", colour = "#1c1c1c", linewidth = 1.1) +
  annotate("rect", xmin = 0.5, xmax = 5.9, ymin = 0, ymax = 4.2, fill = "#0072B2", alpha = 0.85) +
  annotate("text", x = 3.2, y = 2.45, label = "Conteneur du satellite", colour = "white", size = 5, fontface = "bold") +
  annotate("text", x = 3.2, y = 1.85, label = "5,4 m de large, 4,2 m de haut", colour = "white", size = 4.3) +
  annotate("segment", x = 5.9, xend = 6.4, y = 1, yend = 1, arrow = arrow(ends = "both", length = unit(0.08, "inches")), linewidth = 0.6, colour = "#D55E00") +
  annotate("segment", x = 6.15, xend = 6.9, y = 1, yend = 1, linewidth = 0.4) +
  annotate("text", x = 7, y = 1, label = "50 cm libres\nde chaque côté", hjust = 0, size = 4.2, lineheight = 0.95) +
  annotate("segment", x = 4.6, xend = 6.9, y = 4.3, yend = 4.3, linewidth = 0.4) +
  annotate("text", x = 7, y = 4.2, label = "20 cm libres\nau-dessus", hjust = 0, size = 4.2, lineheight = 0.95) +
  annotate("text", x = 7, y = 2.6, label = "Soute :\n6,4 m sur 4,4 m", hjust = 0, size = 4.2, lineheight = 0.95) +
  coord_fixed(xlim = c(-0.1, 9.6), ylim = c(-0.1, 4.6), expand = FALSE) +
  labs(caption = "Sources : ESA, 2019 ; Volga-Dnepr, guide de chargement, 2024. Coupe simplifiée : la soute réelle est arrondie en haut") +
  theme_void(base_size = 13) + theme(plot.caption = element_text(size = 8, colour = "black", hjust = 0, margin = margin(t = 6)))
ggsave("r_soute.png", width = 7.6, height = 4.0, dpi = 220, bg = "white")

# Risque d'ouragan pour un navire parti de Cannes, selon la date de départ
# Données : NOAA, base HURDAT2, ouragans de 1966 à 2025 (64 nœuds et plus), une position toutes les six heures
h <- read.csv("ouragans_1966_2025.csv")
h$t <- as.POSIXct(paste(h$date, h$heure), tz = "UTC")
rad <- pi / 180
km <- function(a, b, c, d) 2 * 6371 * asin(sqrt(sin((c - a) * rad / 2)^2 + cos(a * rad) * cos(c * rad) * sin((d - b) * rad / 2)^2))

# Route : Méditerranée, Gibraltar, puis le plus court chemin jusqu'en Floride
arc <- function(a, b, n = 200) {
  f <- (0:n) / n; x <- c(a, b) * rad; d <- km(a[1], a[2], b[1], b[2]) / 6371
  A <- sin((1 - f) * d) / sin(d); B <- sin(f * d) / sin(d)
  X <- A * cos(x[1]) * cos(x[2]) + B * cos(x[3]) * cos(x[4])
  Y <- A * cos(x[1]) * sin(x[2]) + B * cos(x[3]) * sin(x[4])
  Z <- A * sin(x[1]) + B * sin(x[3])
  cbind(atan2(Z, sqrt(X^2 + Y^2)), atan2(Y, X)) / rad
}
r <- rbind(c(43.65, 7.25), c(41.9, 5.5), c(40.6, 3.9), c(38.3, 1), c(36.9, -1.2), c(36, -4), c(35.95, -5.6), arc(c(35.9, -7), c(28.6, -79.5)), c(28.41, -80.6))
s <- c(0, cumsum(km(r[-nrow(r), 1], r[-nrow(r), 2], r[-1, 1], r[-1, 2])))
duree <- 15                                        # jours de mer, comme Euclid en 2023
position <- function(j) cbind(approx(s, r[, 1], j / duree * max(s))$y, approx(s, r[, 2], j / duree * max(s))$y)

# Pour chaque date de départ : part des soixante années où un ouragan passe à moins de 500 km du navire
risque <- function(mois_jour, rayon = 500) mean(sapply(1966:2025, function(a) {
  depart <- as.POSIXct(paste0(a, "-", mois_jour), tz = "UTC") + 2 * 86400     # convoi et chargement : deux jours
  j <- as.numeric(difftime(h$t, depart, units = "days")); k <- j >= 0 & j <= duree
  if (!any(k)) return(FALSE)
  n <- position(j[k]); any(km(h$latitude[k], h$longitude[k], n[, 1], n[, 2]) <= rayon)
}))
jours <- seq(as.Date("2027-04-24"), as.Date("2027-12-08"), 1)
brut <- sapply(format(jours, "%m-%d"), risque)
g <- data.frame(jour = jours, risque = 100 * as.numeric(stats::filter(brut, rep(1 / 15, 15))))      # moyenne sur quinze jours
g <- subset(g, !is.na(risque) & jour <= as.Date("2027-11-30"))
write.csv(data.frame(depart = g$jour, risque_pour_cent = round(g$risque, 1)), "risque_ouragan_par_depart.csv", row.names = FALSE)
c(longueur_km = max(s), maximum = max(g$risque), jour_max = format(g$jour[which.max(g$risque)], "%d %m"))
g[g$jour %in% as.Date(c("2027-07-20", "2027-07-26", "2027-08-13", "2027-09-01", "2027-09-26", "2027-10-13", "2027-10-26", "2027-11-12")), ]

ggplot(g, aes(jour, risque)) +
  annotate("rect", xmin = as.Date("2027-08-13"), xmax = as.Date("2027-11-12"), ymin = 0, ymax = Inf, fill = "#E69F00", alpha = 0.18) +
  annotate("text", x = as.Date("2027-08-16"), y = 27.5, label = "Départs possibles de SICRAL 3B\npar navire", hjust = 0, size = 4.1, lineheight = 0.95) +
  geom_hline(yintercept = 5, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = as.Date("2027-05-02"), y = 6.1, label = "Limite choisie : 5 %", hjust = 0, size = 4.1) +
  geom_line(colour = "#0072B2", linewidth = 1.2) +
  scale_x_date(breaks = as.Date(paste0("2027-", c("05", "06", "07", "08", "09", "10", "11", "12"), "-01")), labels = c("mai", "juin", "juillet", "août", "sept.", "oct.", "nov.", "déc."), limits = as.Date(c("2027-05-01", "2027-12-01"))) +
  scale_y_continuous(limits = c(0, 30), breaks = seq(0, 30, 5), expand = expansion(mult = c(0, 0.02))) +
  labs(x = "Date de départ de Cannes", y = "Traversées qui passent à moins\nde 500 km d’un ouragan, en %", caption = "Calcul : 60 années rejouées, de 1966 à 2025, moyenne sur quinze jours. Données : NOAA, HURDAT2 (ouragans_1966_2025.csv)") +
  theme_bw(base_size = 13) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(), legend.position = "top", legend.justification = "left", axis.text = element_text(colour = "black"), plot.caption = element_text(size = 8, colour = "black", hjust = 0))
ggsave("r_ouragans.png", width = 7.6, height = 4.3, dpi = 220)

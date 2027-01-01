# Moteurs LEAP de Casablanca à Toulouse : gabarit, puis coût de l'attente
# Calculs détaillés dans safran.xlsx
library(ggplot2)

g <- data.frame(nom = c("Moteur LEAP-1A", "Limite routière européenne", "Moteur sur son berceau"),
                mm = c(2533, 2550, 2591), type = c("Pièce", "Limite", "Pièce"))
g$nom <- factor(g$nom, levels = rev(g$nom))
ggplot(g, aes(mm / 1000, nom, colour = type)) +
  geom_vline(xintercept = 2.55, linetype = "dashed", linewidth = 0.5) +
  geom_segment(aes(x = 2.55, xend = mm / 1000, yend = nom), linewidth = 2.2) +
  geom_point(size = 5) +
  geom_text(aes(label = paste0(format(mm / 1000, decimal.mark = ",", nsmall = 3), " m")), nudge_y = 0.32, size = 4.4, colour = "black") +
  scale_colour_manual(values = c("Pièce" = "#D55E00", "Limite" = "#0072B2"), guide = "none") +
  scale_x_continuous(limits = c(2.52, 2.605), breaks = c(2.52, 2.54, 2.56, 2.58, 2.60), labels = function(x) format(x, decimal.mark = ",", nsmall = 2)) +
  labs(x = "Largeur en mètres (l’axe commence à 2,52 m)", y = NULL, caption = "Sources : EASA, certificat E.110 ; directive 96/53/CE ; Dedienne Aerospace, 2022") +
  theme_bw(base_size = 13) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.y = element_blank(), axis.text = element_text(colour = "black", size = 12), plot.caption = element_text(size = 8, colour = "black", hjust = 0))
ggsave("r_gabarit_leap.png", width = 7.6, height = 3.1, dpi = 220)

# jours porte à porte : route à 540 km par jour, un jour de port et de douane, attente moyenne du bateau
porte <- function(km, mer, departs) km / 540 + mer / 24 + 1 + 7 / departs / 2
alg   <- porte(399 + 1447, 1.5, 14)
sete1 <- porte(399 + 240, 49, 1)
sete2 <- porte(399 + 240, 49, 2)
c(alg, sete1, sete2)
evite <- (1447 - 240) * 3 / 2             # dollars par moteur : 3 dollars par km, deux moteurs par camion
prix  <- seq(0, 15, 0.1)
cout  <- function(j) prix * 1e6 * 0.08 / 365 * j / 1000
d <- rbind(data.frame(p = prix, c = cout(sete1 - alg), cas = "Un bateau par semaine"), data.frame(p = prix, c = cout(sete2 - alg), cas = "Deux bateaux par semaine"))
d$cas <- factor(d$cas, levels = c("Un bateau par semaine", "Deux bateaux par semaine"))
ggplot(d, aes(p, c, colour = cas)) +
  geom_hline(yintercept = evite / 1000, linetype = "dashed", linewidth = 0.6) +
  geom_line(linewidth = 1.2) +
  annotate("text", x = 15, y = 1.3, label = "Route évitée en passant par Sète : 1 800 dollars", hjust = 1, size = 4) +
  scale_colour_manual(values = c("#D55E00", "#0072B2")) +
  scale_x_continuous(breaks = seq(0, 15, 3), expand = expansion(mult = 0.01)) +
  scale_y_continuous(breaks = seq(0, 10, 2)) +
  labs(x = "Prix du moteur, en millions de dollars", y = "Coût de l’attente, en milliers\nde dollars par moteur", colour = NULL,
       caption = "Prix catalogue de 2017 : 14,5 millions de dollars. Coût du capital : 8 % par an (hypothèse). Données : safran.xlsx") +
  theme_bw(base_size = 13) +
  theme(panel.grid.minor = element_blank(), legend.position = "top", legend.justification = "left", axis.text = element_text(colour = "black"), plot.caption = element_text(size = 8, colour = "black", hjust = 0))
ggsave("r_attente_leap.png", width = 7.6, height = 4.3, dpi = 220)

# Jours de grand vent dans le détroit de Gibraltar, 2016 à 2026 (Open-Meteo, réanalyse)
v <- read.csv("vent_gibraltar_2016_2026.csv"); v$date <- as.Date(v$date)
v$fort <- v$rafale_max_kmh >= 100
crise <- subset(v, date >= as.Date("2026-01-21") & date <= as.Date("2026-02-15"))
c(jours_de_la_crise = sum(crise$fort), total = sum(v$fort), par_an = sum(v$fort) / 11)
suite <- rle(v$fort); max(suite$lengths[suite$values])               # plus longue suite de jours
max(stats::filter(as.numeric(v$fort), rep(1, 10), sides = 1), na.rm = TRUE)   # au plus sur dix jours
a <- aggregate(fort ~ format(date, "%Y"), v, sum); names(a) <- c("an", "jours"); a
ggplot(a, aes(an, jours)) +
  geom_col(width = 0.7, fill = "#0072B2") +
  geom_text(aes(label = jours), vjust = -0.5, size = 4.2) +
  scale_y_continuous(limits = c(0, 12.5), breaks = seq(0, 12, 2), expand = expansion(mult = c(0, 0.02))) +
  labs(x = NULL, y = "Jours avec des rafales\nde 100 km/h ou plus", caption = "Source : Open-Meteo, vent modélisé devant Tanger Med, jusqu’au 28 décembre 2026. Données : vent_gibraltar_2016_2026.csv") +
  theme_bw(base_size = 13) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(), legend.position = "top", legend.justification = "left", axis.text = element_text(colour = "black"), plot.caption = element_text(size = 8, colour = "black", hjust = 0))
ggsave("r_vent.png", width = 7.6, height = 3.9, dpi = 220)

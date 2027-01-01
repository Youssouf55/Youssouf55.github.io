# De Hyderabad à Mérignac : durée de quatre trajets, en jours
# Hypothèses et sources dans dassault.xlsx
library(ggplot2)
etapes <- c("Route en Inde", "Port indien", "Mer", "Port et douane", "Ferry et route en Europe")
cas <- c("Valence, par Le Cap (retenu)", "Tanger Med, par Suez", "Tanger Med, si Suez ferme", "Algésiras, avec Karachi")
mer <- c(33, 23, 29, 25); route <- c(2, 5, 5, 4)
d <- do.call(rbind, lapply(1:4, function(i) data.frame(cas = cas[i], etape = etapes, j = c(3, 5, mer[i], 3, route[i]))))
d$cas   <- factor(d$cas, levels = rev(cas))
d$etape <- factor(d$etape, levels = etapes)
tot <- aggregate(j ~ cas, d, sum); tot
ggplot(d, aes(j, cas, fill = etape)) +
  geom_col(width = 0.62, position = position_stack(reverse = TRUE), colour = "white", linewidth = 0.4) +
  geom_text(data = subset(d, etape == "Mer"), aes(x = 8 + j / 2, label = j), colour = "white", size = 4.4, fontface = "bold") +
  geom_text(data = tot, aes(x = j, y = cas, label = paste(j, "jours")), inherit.aes = FALSE, hjust = -0.15, size = 4.4) +
  scale_fill_manual(values = c("#E69F00", "#F0C75E", "#0072B2", "#7FB7D6", "#009E73")) +
  scale_x_continuous(breaks = seq(0, 60, 10), limits = c(0, 64), expand = expansion(mult = c(0, 0.01))) +
  labs(x = "Jours depuis le départ de Hyderabad", y = NULL, fill = NULL,
       caption = "Sources et hypothèses : dassault.xlsx. Les durées des ports et des routes sont estimées") +
  guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
  theme_bw(base_size = 13) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.y = element_blank(), legend.position = "top", legend.justification = "left", axis.text = element_text(colour = "black"), plot.caption = element_text(size = 8, colour = "black", hjust = 0))
ggsave("r_delais_rafale.png", width = 7.6, height = 4.0, dpi = 220)

# Porte-conteneurs vus chaque jour à trois passages, moyenne par mois (FMI, PortWatch)
p <- read.csv("passages_2023_2026.csv"); p$mois <- as.Date(paste0(substr(p$date, 1, 7), "-01"))
m <- aggregate(porte_conteneurs ~ mois + passage, p, mean)
avant <- aggregate(porte_conteneurs ~ passage, subset(p, date < "2023-12-01"), mean); avant
subset(m, mois == as.Date("2026-12-01"))
fin <- subset(m, mois == max(mois))
ggplot(m, aes(mois, porte_conteneurs, colour = passage)) +
  geom_line(linewidth = 1.1) +
  geom_text(data = fin, aes(label = paste0(passage, " : ", round(porte_conteneurs))), hjust = -0.06, size = 4.2, show.legend = FALSE) +
  scale_colour_manual(values = c("Bab el-Mandeb" = "#D55E00", "Le Cap" = "#009E73", "Suez" = "#0072B2")) +
  scale_x_date(breaks = as.Date(paste0(2023:2027, "-01-01")), labels = paste("janvier\n", 2023:2027, sep = ""), limits = as.Date(c("2023-01-01", "2027-11-15"))) +
  scale_y_continuous(limits = c(0, 23), expand = expansion(mult = c(0, 0.02))) +
  labs(x = NULL, y = "Porte-conteneurs par jour", colour = NULL, caption = "Source : FMI, PortWatch, d’après les signaux des navires, jusqu’au 27 décembre 2026. Données : passages_2023_2026.csv") +
  theme_bw(base_size = 13) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(), legend.position = "none", axis.text = element_text(colour = "black"), plot.caption = element_text(size = 8, colour = "black", hjust = 0))
ggsave("r_passages.png", width = 7.6, height = 4.2, dpi = 220)

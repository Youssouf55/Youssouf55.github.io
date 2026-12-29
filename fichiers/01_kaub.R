# Niveau du Rhin à Kaub, juin à décembre 2026
# Données : relevés quotidiens publiés par Contargo, saisis dans kaub_2026.csv

library(ggplot2)

kaub <- read.csv2("kaub_2026.csv")
kaub$date <- as.Date(kaub$date)

# Combien de jours sous chaque seuil ?
nrow(kaub)                 # jours relevés
sum(kaub$cm <= 100)        # le train devient moins cher que la péniche
sum(kaub$cm < 78)          # seuil des économistes de Kiel
sum(kaub$cm <= 80)         # le supplément n'a plus de tarif
range(kaub$cm)

# Jours où le train était moins cher ET la ligne de la rive droite fermée
debut <- as.Date("2026-07-10")
fin   <- as.Date("2026-12-11")
sum(kaub$cm <= 100 & kaub$date >= debut & kaub$date <= fin)

mois <- c("juin", "juil.", "août", "sept.", "oct.", "nov.", "déc.")

ggplot(kaub, aes(date, cm)) +
  annotate("rect", xmin = debut, xmax = fin, ymin = -Inf, ymax = Inf, fill = "#E69F00", alpha = 0.22) +
  annotate("text", x = debut + 3, y = 232, label = "Ligne de fret de la rive droite fermée", hjust = 0, size = 3.9, colour = "black") +
  geom_hline(yintercept = 100, colour = "#D55E00", linetype = "dashed", linewidth = 0.8) +
  geom_hline(yintercept = 78, colour = "#D55E00", linetype = "dotted", linewidth = 0.9) +
  annotate("text", x = as.Date("2026-06-01"), y = 91, label = "100 cm", hjust = 0, size = 3.6, colour = "#B34700") +
  annotate("text", x = as.Date("2026-06-01"), y = 69, label = "78 cm", hjust = 0, size = 3.6, colour = "#B34700") +
  geom_line(linewidth = 1, colour = "#0072B2") +
  geom_point(data = kaub[which.min(kaub$cm), ], size = 2.8, colour = "#0072B2") +
  annotate("text", x = kaub$date[which.min(kaub$cm)], y = -20, label = "1er octobre : \u22126 cm", size = 3.7) +
  scale_x_date(breaks = as.Date(paste0("2026-", 6:12, "-01")), labels = mois, expand = expansion(mult = 0.01)) +
  scale_y_continuous(breaks = seq(0, 250, 50), limits = c(-25, 245)) +
  labs(x = NULL, y = "Niveau à Kaub (cm)",
       caption = "Source : Contargo, Deutsche Bahn") +
  theme_bw(base_size = 13) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        plot.caption = element_text(size = 6.5, colour = "black", hjust = 0),
        axis.text = element_text(colour = "black"))

ggsave("r_kaub.png", width = 7.6, height = 4.5, dpi = 220)

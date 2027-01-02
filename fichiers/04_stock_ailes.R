# Ailes d'A350 à Toulouse si les six BelugaXL s'arrêtent
# Une unité = une paire d'ailes, donc un avion. Calculs détaillés dans ailes.xlsx
library(ggplot2)

cadence <- 12 * 12 / 365                 # paires d'ailes montées par jour, objectif Airbus pour 2028
boucle  <- (121 + 122 + 127) / 60        # heures de vol Toulouse, Broughton, Brême, Toulouse
rythme  <- 7600 / 5 / (365 / 7)          # heures par semaine d'un BelugaST, moyenne de la flotte
avance  <- 3                             # paires gardées à Toulouse, proposition de l'étude
en_vol  <- 5                             # jours pour remettre en ligne des BelugaST qui volent encore, hypothèse
sommeil <- 30                            # jours pour remettre en ligne des BelugaST stockés, hypothèse
livre   <- 2 * rythme / boucle / 2 / 7   # paires livrées par jour par deux BelugaST, une aile par vol

jours <- 0:60
stock <- function(retour) {
  s <- numeric(61); s[1] <- avance
  for (i in 2:61) s[i] <- min(avance, s[i - 1] - cadence + if (jours[i] > retour) livre else 0)
  s
}
a <- stock(en_vol); b <- stock(sommeil); c0 <- stock(Inf)
c(heures_par_semaine = 24 * 12 / 365 * 7 * boucle, jour_zero = avance / cadence, minimum_en_vol = min(a), minimum_sommeil = min(b), sans_secours = c0[61])

noms <- c("Deux BelugaST en vol", "Deux BelugaST en sommeil", "Aucun BelugaST")
d <- rbind(data.frame(j = jours, s = a, cas = noms[1]), data.frame(j = jours, s = b, cas = noms[2]), data.frame(j = jours, s = c0, cas = noms[3]))
d$cas <- factor(d$cas, levels = noms)

ggplot(d, aes(j, s, colour = cas)) +
  annotate("rect", xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = 0, fill = "#D55E00", alpha = 0.09) +
  geom_hline(yintercept = 0, linewidth = 0.5) +
  geom_line(linewidth = 1.2) +
  annotate("text", x = 1, y = -19.5, label = "Avions sans ailes", hjust = 0, size = 4, colour = "black") +
  scale_colour_manual(values = c("#0072B2", "#8A6D00", "#D55E00")) +
  scale_x_continuous(breaks = seq(0, 60, 10), expand = expansion(mult = 0.01)) +
  scale_y_continuous(breaks = seq(-20, 5, 5), limits = c(-21.5, 4.5)) +
  labs(x = "Jours après l’arrêt des six BelugaXL", y = "Paires d’ailes disponibles", colour = NULL,
       caption = "Calcul : trois paires d’avance, 12 avions par mois, 6 h 10 de vol par aile. Données : ailes.xlsx") +
  guides(colour = guide_legend(ncol = 1)) +
  theme_bw(base_size = 13) +
  theme(panel.grid.minor = element_blank(), legend.position = "top", legend.justification = "left", legend.margin = margin(0, 0, 0, 0),
        plot.caption = element_text(size = 8, colour = "black", hjust = 0), axis.text = element_text(colour = "black"))
ggsave("r_stock.png", width = 7.6, height = 5, dpi = 220)

# Livraisons annuelles d'A350, fichier officiel d'Airbus (commandes et livraisons, novembre 2026)
l <- read.csv("livraisons_a350_par_an.csv")
l$quoi <- ifelse(l$annee == 2026, "onze mois", "année entière")
ggplot(l, aes(annee, a350_livres, fill = quoi)) +
  geom_col(width = 0.7, show.legend = FALSE) +
  geom_text(aes(label = a350_livres), vjust = -0.5, size = 4.2) +
  geom_hline(yintercept = 144, linetype = "dashed", linewidth = 0.6, colour = "#D55E00") +
  annotate("text", x = 2013.5, y = 149, label = "Objectif de 12 par mois en 2028 : 144", hjust = 0, size = 4.2) +
  scale_fill_manual(values = c("#0072B2", "#7FB7D6")) +
  scale_x_continuous(breaks = 2014:2026, labels = c(2014:2025, "2026\n(11 mois)")) +
  scale_y_continuous(limits = c(0, 155), expand = expansion(mult = c(0, 0.02))) +
  labs(x = NULL, y = "A350 livrés", caption = "Source : Airbus, commandes et livraisons, 30 novembre 2026") +
  theme_bw(base_size = 13) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(), legend.position = "top", legend.justification = "left", axis.text = element_text(colour = "black"), plot.caption = element_text(size = 8, colour = "black", hjust = 0))
ggsave("r_livraisons_a350.png", width = 7.6, height = 4.2, dpi = 220)

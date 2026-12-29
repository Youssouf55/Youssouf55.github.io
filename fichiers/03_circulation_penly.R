# Graphique de circulation de la ligne Rouxmesnil - Penly
# Axe horizontal : l'heure. Axe vertical : la distance. Un trait oblique = un train.

library(ggplot2)

longueur <- 27                  # km, EDF
vitesse  <- 25                  # km/h, EDF
marge    <- 10                  # minutes entre deux trains, hypothèse
decharge <- 120                 # minutes pour vider un train, hypothèse

trajet <- longueur / vitesse * 60
trajet                          # 65 minutes

train <- function(depart, sens, cas, n) {
  data.frame(h = 8 + c(depart, depart + trajet) / 60,
             km = if (sens == "aller") c(0, longueur) else c(longueur, 0),
             sens = sens, cas = cas, n = paste(cas, n))
}

# Ce qu'EDF annonce : 2 trains, donc 4 passages
a <- "Annoncé par EDF : 2 trains par jour"
retour1 <- trajet + decharge
depart2 <- retour1 + trajet + marge
annonce <- rbind(train(0, "aller", a, 1), train(retour1, "retour", a, 2),
                 train(depart2, "aller", a, 3), train(depart2 + retour1, "retour", a, 4))

# Ce que la voie unique permet entre 8 h et 20 h : un train part quand le précédent est arrivé
b <- "Possible sur la voie : 4 trains par jour"
departs <- seq(0, by = trajet + marge, length.out = 8)
max(departs) + trajet           # minutes après 8 h : doit rester sous 720
possible <- do.call(rbind, lapply(1:8, function(i) train(departs[i], ifelse(i %% 2 == 1, "aller", "retour"), b, i)))

tout <- rbind(annonce, possible)
tout$cas <- factor(tout$cas, levels = c(a, b))

# Part du temps où la voie est occupée
4 * trajet / 720
8 * trajet / 720

ggplot(tout, aes(h, km, group = n, colour = sens)) +
  geom_line(linewidth = 1.4) +
  facet_wrap(~cas, ncol = 1) +
  scale_x_continuous(breaks = seq(8, 20, 2), labels = paste(seq(8, 20, 2), "h"), limits = c(8, 20), expand = c(0, 0.15)) +
  scale_y_continuous(breaks = c(0, longueur), labels = c("Rouxmesnil", "Penly")) +
  scale_colour_manual(values = c(aller = "#D55E00", retour = "#0072B2"), labels = c("Train plein", "Train vide")) +
  labs(x = NULL, y = NULL, colour = NULL,
       caption = "Source : EDF. Hypothèses : 10 min entre deux trains, 2 h de déchargement") +
  theme_bw(base_size = 13) +
  theme(panel.grid.minor = element_blank(), legend.position = "top", strip.background = element_rect(fill = "#D6EAF5"),
        strip.text = element_text(hjust = 0, colour = "black", face = "bold"), plot.caption = element_text(size = 6.5, colour = "black", hjust = 0),
        axis.text = element_text(colour = "black"))

ggsave("r_circulation.png", width = 7.6, height = 5.2, dpi = 220)

# Coupe topographique nord-sud de la vallée de la Romanche, au droit des Ruines de Séchilienne
# Altitudes : service altimétrique de l'IGN (RGE ALTI), un point tous les 28 m

library(ggplot2)

coupe <- read.csv2("coupe_sechilienne.csv")
names(coupe) <- c("x", "z")
coupe <- subset(coupe, x > 900 & x < 5200)
coupe$x <- (coupe$x - 900) / 1000

ruines <- subset(coupe, x > 1.63 & x < 2.27)      # versant instable, contour OpenStreetMap
route  <- data.frame(x = 2.505, z = 366)          # RD 1091 actuelle, versant opposé
riv    <- data.frame(x = 2.34,  z = 328)

ggplot(coupe, aes(x, z)) +
  geom_area(fill = "#BFE3D5") +
  geom_line(linewidth = 0.8, colour = "#00604A") +
  geom_line(data = ruines, colour = "#D55E00", linewidth = 2.6) +
  geom_point(data = riv, colour = "#0072B2", size = 3.6) +
  geom_point(data = route, size = 3.2) +
  annotate("text", x = 1.55, y = 560, label = "Ruines de Séchilienne\nversant instable", hjust = 1, size = 3.8, colour = "#B34700", lineheight = 0.95) +
  annotate("segment", x = 1.58, xend = 1.88, y = 570, yend = 620, colour = "#B34700") +
  annotate("text", x = 2.34, y = 215, label = "Romanche\n328 m", size = 3.6, colour = "#005A8C", lineheight = 0.95) +
  annotate("segment", x = 2.51, xend = 2.62, y = 385, yend = 690) +
  annotate("text", x = 2.62, y = 760, label = "Route actuelle\n366 m", size = 3.8, lineheight = 0.95) +
  annotate("text", x = 0.02, y = 1210, label = "Nord", hjust = 0, size = 3.8, fontface = "bold") +
  annotate("text", x = 4.28, y = 1210, label = "Sud", hjust = 1, size = 3.8, fontface = "bold") +
  scale_x_continuous(expand = c(0, 0), breaks = 0:4) +
  scale_y_continuous(breaks = seq(200, 1200, 200), expand = c(0, 0)) +
  coord_fixed(ratio = 1 / 1000 * 1.6, ylim = c(150, 1260)) +
  labs(x = "Distance (km)", y = "Altitude (m)",
       caption = "Source : IGN, OpenStreetMap. Hauteurs exagérées 1,6 fois") +
  theme_bw(base_size = 13) +
  theme(panel.grid.minor = element_blank(), plot.caption = element_text(size = 6.5, colour = "black", hjust = 0),
        axis.text = element_text(colour = "black"))

ggsave("r_coupe.png", width = 7.6, height = 4.4, dpi = 220)

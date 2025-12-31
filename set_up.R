## ======================= Load Required Packages ==============================

packages <- c(
  "tidyverse",
  "FITfileR",
  "ggtext",
  "showtext"
)

lapply(packages, library, character.only = TRUE)


## ============================= Load Fonts ====================================

font_add_google("Source Sans Pro")
FONT_FAMILY <- "Source Sans Pro"

showtext_auto()
showtext_opts(dpi = 1000)


## ========================= Create ggplot Themes ==============================

theme1 <- theme(
  panel.grid.major.y = element_line(color = "gray80",
                                    linewidth = 0.5),
  axis.text.x = element_text(family = FONT_FAMILY,
                             angle = 90,
                             hjust = 1,
                             vjust = 0.5,
                             margin = margin(t = 6),
                             color = "black",
                             size = 8),
  axis.text.y = element_text(family = FONT_FAMILY,
                             color = "black",
                             hjust = 1,
                             margin = margin(r = 6),
                             size = 8),
  plot.title = element_text(family = FONT_FAMILY,
                            face = "bold",
                            size = 12,
                            color = "black"),
  plot.subtitle = element_text(family = FONT_FAMILY,
                               size = 9,
                               margin = margin(t = 3, b = 5)),
  axis.ticks = element_blank(),
  plot.margin = margin(10,10,10,10),
  plot.background = element_rect(fill = "white",
                                 color = NA)
)

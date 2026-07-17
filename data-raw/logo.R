library(hexSticker)
library(magick)
library(dplyr)
library(hexSticker)

img <- image_read("data-raw/figures/tufman2r_logo_transp.png")

res <- img %>% 
  image_fill(color = "none", point = "+45")

# Build the sticker with NO package text (package = "")
p <- sticker(res, package = "", p_size = 18,
             s_x = 1.05, s_y = 0.9, s_width = 1.1, s_height = 14,
             h_fill = "#012078", h_color = "#a1b7fb",
             filename = "data-raw/figures/tufman2r_base.png")  # dummy save, overwritten below

# Add two-color text manually
p_final <- p +
  annotate("text", x = 0.85, y = 1.55, label = "tufman",
           size = 45 / 2.845276, colour = "white") +
  annotate("text", x = 1.25, y = 1.55, label = "  2R",
           size = 45 / 2.845276, colour = "#16bfc8")
p_final
# Save the final version
ggsave("data-raw/figures/tufman2r.png", plot = p_final,
       width = 43.9, height = 50.8, units = "mm", dpi = 300, bg = "transparent")





library(dplyr)
library(tidyr)
library(sf)
library(rmapshaper)
library(ggplot2)
library(patchwork)
library(cartogram)

setwd("~/Documents/code/dosull.github.io/posts/2026/12/11")

election <- st_read("final-election-results.gpkg") |>
  ms_simplify(keep = 0.15)

ggplot() +
  geom_sf(data = election, fill = "grey", colour = "white", lwd = 0.2) +
  facet_wrap(~type) +
  theme_void()

lab <- ggplot() +
  geom_sf(
    data = election |> filter(type != "Māori"),
    aes(fill = Labour_party),
    colour = "lightgrey",
    lwd = 0.1
  ) +
  scale_fill_distiller(
    palette = "Reds",
    direction = 1,
    name = "% vote Labour"
  ) +
  theme_void()

nat <- ggplot() +
  geom_sf(
    data = election |> filter(type != "Māori"),
    aes(fill = National_party),
    colour = "lightgrey",
    lwd = 0.1
  ) +
  scale_fill_distiller(
    palette = "Blues",
    direction = 1,
    name = "% vote National"
  ) +
  theme_void()

(lab | nat) + plot_layout(guides = "collect")


carto_by_voters <- election |>
  filter(type != "Māori") |>
  cartogram_cont("voters")

carto_by_urban <- election |>
  filter(type != "Māori") |>
  mutate(
    make_urban_visible = if_else(area < 1000, 1000, area)
  ) |>
  cartogram_cont("make_urban_visible")

lab_carto1 <- ggplot() +
  geom_sf(
    data = carto_by_voters,
    aes(fill = Labour_party),
    colour = "lightgrey",
    lwd = 0.1
  ) +
  scale_fill_distiller(
    palette = "Reds",
    direction = 1
  ) +
  guides(fill = "none") +
  theme_void()

lab_carto2 <- ggplot() +
  geom_sf(
    data = carto_by_urban,
    aes(fill = Labour_party),
    colour = "lightgrey",
    lwd = 0.1
  ) +
  scale_fill_distiller(
    palette = "Reds",
    direction = 1,
    name = "% vote Labour"
  ) +
  theme_void() +
  theme(
    legend.position = "inside",
    legend.position.inside = c(0.25, 0.75)
  )

lab_carto1 | lab_carto2


hexes <- st_read("spinoff-hex-map-final-results.gpkg")

grn_hex <- ggplot() +
  geom_sf(
    data = hexes,
    aes(fill = Green_party),
    colour = "lightgrey",
    lwd = 0.1
  ) +
  scale_fill_distiller(
    palette = "Greens",
    direction = 1,
    name = "% vote Green"
  ) +
  theme_void() +
  theme(
    legend.position = "inside",
    legend.position.inside = c(0.2, 0.6)
  )

act_hex <- ggplot() +
  geom_sf(
    data = hexes,
    aes(fill = ACT_party),
    colour = "lightgrey",
    lwd = 0.1
  ) +
  scale_fill_distiller(
    palette = "RdPu",
    direction = 1,
    name = "% vote ACT"
  ) +
  theme_void() +
  theme(
    legend.position = "inside",
    legend.position.inside = c(0.2, 0.6)
  )

grn_hex | act_hex


votes_percent <- electorates |>
  st_drop_geometry() |>
  mutate(ypos = ns_order)

vp_grid <- votes_percent |>
  select(-starts_with("Total")) |>
  pivot_longer(
    cols = TPM_candidate:ACT_party,
    values_to = "%Vote",
    names_to = c("Party", "Candidate"),
    names_sep = "_"
  ) |>
  mutate(
    xpos = rep(c(seq(1, 13, 2), seq(2, 14, 2)), 71) +
      if_else(group != "Te Ika-a-Māui", 24, 0),
    ypos = ypos +
      if_else(group == "Te Waipounamu", 49, if_else(group == "Māori", -26, 0))
  )

electorate_names <- vp_grid |>
  select(electorate, ypos, xpos) |>
  group_by(electorate) |>
  summarise(xpos = min(xpos) - 1, ypos = mean(ypos))

ggplot() +
  geom_tile(
    data = vp_grid,
    aes(x = xpos, y = ypos, fill = Party, alpha = `%Vote`)
  ) +
  scale_fill_manual(
    breaks = c(
      "TPM",
      "Green",
      "Labour",
      "Opportunity",
      "NZFirst",
      "National",
      "ACT"
    ),
    # values = c("firebrick", "forestgreen", "red2", "turquoise4",
    #            "black", "dodgerblue3", "magenta")) +
    values = c(
      "firebrick",
      "#008822",
      "red",
      "#00cc99",
      "black",
      "#0066ff",
      "#ee00cc"
    )
  ) +
  geom_text(
    data = electorate_names,
    aes(label = electorate, y = ypos, x = xpos),
    hjust = 1
  ) +
  annotate(
    "text",
    x = c(0, 24, 24) + 7.5,
    y = c(67, 67, 48) + 0.25,
    hjust = 0.5,
    size = 4.5,
    label = c(
      "Te Ika-a-Māui (North Island)",
      "Te Waipounamu (South Island)",
      "Māori Electorates"
    )
  ) +
  annotate(
    "text",
    x = c(seq(0, 12, 2) + 1.5, seq(24, 36, 2) + 1.5),
    y = rep(66, 14),
    hjust = 0.5,
    size = 3.5,
    fontface = 3,
    label = rep(c("TPM", "Grn", "Lab", "Opp", "NZF", "Nat", "ACT"), 2)
  ) +
  annotate(
    "text",
    x = 19,
    y = 23,
    label = "Intensity of colour in box indicates % vote:\n   left-hand box is Candidate Vote\n   right-hand box the Party Vote.",
    hjust = 0,
    size = 3.5
  ) +
  coord_equal(xlim = c(-8, 38)) +
  theme_void() +
  theme(
    legend.direction = "horizontal",
    legend.byrow = TRUE,
    legend.position = "inside",
    legend.position.inside = c(0.75, 0.25)
  )

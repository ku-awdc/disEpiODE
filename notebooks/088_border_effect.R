devtools::load_all()

landscape <- create_landscape(world_scale <- 1)
# landscape <- landscape$landscape

common_cellarea <- 1 / 42
# common_cellarea <- 1 / 22
# common_cellarea <- 1 / 10
common_cellarea <- 0.55
common_cellarea <- 0.33

square_grid <- create_grid(
  landscape = landscape,
  patch_area = common_cellarea
)

triangle_grid <- create_grid(
  landscape = landscape,
  patch_area = common_cellarea,
  grid_type = "triangle"
)

square_grid_centred <- create_grid(
  landscape = landscape,
  patch_area = common_cellarea,
  # center_as_centroid = TRUE
  middle = TRUE
)

triangle_grid_centred <- create_grid(
  landscape = landscape,
  patch_area = common_cellarea,
  grid_type = "triangle",
  middle = TRUE
)

grids <- bind_rows(
  `triangle, corner` = triangle_grid,
  `square, corner` = square_grid,
  `triangle, middle` = triangle_grid_centred,
  `square, middle` = square_grid_centred,
  .id = "grid type",
) %>%
  separate_wider_delim(`grid type`, delim = ", ", names = c("shape", "centering")) %>%
  mutate(across(c(shape, centering), forcats::fct_inorder)) %>%
  st_sf()

ggplot() +
  geom_sf(data = landscape, fill = NA, linetype = "dashed") +
  geom_sf(data = grids, fill = NA) +
  facet_grid(centering ~ shape) +
  coord_sf(expand = FALSE) +
  labs(fill = NULL) +
  ggpubr::labs_pubr(15) +
  ggpubr::theme_pubr(15) +
  theme(
    strip.placement = "outside",
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    axis.line = element_blank(),
    axis.title = element_blank(),
    legend.direction = "horizontal",
    legend.margin = ggplot2::margin(),
    plot.margin = ggplot2::unit(1 + c(0,0,0,0), "pt")
  ) +
  theme(legend.position = "bottom") +
  NULL

ggsave(
  filename = "figures/088_border_effect_grid_plot.svg",
  device = svglite::svglite,
  scale = 1.5
)




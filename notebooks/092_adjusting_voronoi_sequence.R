devtools::load_all()


landscape <- create_landscape(1)
seq_voronoi_grids <- seq_voronoi(landscape, n = 25)

p_basic <- ggplot() +
  geom_sf(data = landscape, fill = NA) +
  geom_sf(
    data = seq_voronoi_grids[[length(seq_voronoi_grids)]], 
    fill = NA, linetype = "dotted",
    color = "grey40"
  ) +
  coord_sf(expand = FALSE) +
  scale_x_continuous(breaks = c(0, 1), sec.axis = dup_axis()) +
  scale_y_continuous(breaks = c(0, 1), sec.axis = dup_axis()) +
  ggpubr::labs_pubr(15) +
  ggpubr::theme_pubr(15) +
  theme(
    axis.line = element_blank(),
    axis.ticks = element_blank(),
    legend.margin = ggplot2::margin(),
    plot.margin = ggplot2::unit(1 + c(0, 0, 0, 0), "pt")
    # plot.margin = margin(t = 20, "pt")
  ) +
  NULL


p_basic +
  geom_sf(data = seq_voronoi_grids[[1]], fill = NA)
p_basic +
  geom_sf(data = seq_voronoi_grids[[2]], fill = NA)
p_basic +
  geom_sf(data = seq_voronoi_grids[[3]], fill = NA)
p_basic +
  geom_sf(data = seq_voronoi_grids[[4]], fill = NA)
p_basic +
  geom_sf(data = seq_voronoi_grids[[5]], fill = NA)
p_basic +
  geom_sf(data = seq_voronoi_grids[[5]], fill = NA)
p_basic +
  geom_sf(data = seq_voronoi_grids[[6]], fill = NA)
p_basic +
  geom_sf(data = seq_voronoi_grids[[7]], fill = NA)
p_basic +
  geom_sf(data = seq_voronoi_grids[[8]], fill = NA)
p_basic +
  geom_sf(data = seq_voronoi_grids[[9]], fill = NA)
p_basic +
  geom_sf(data = seq_voronoi_grids[[10]], fill = NA)
p_basic +
  geom_sf(data = seq_voronoi_grids[[11]], fill = NA)
p_basic +
  geom_sf(data = seq_voronoi_grids[[12]], fill = NA)
p_basic +
  geom_sf(data = seq_voronoi_grids[[13]], fill = NA)
p_basic +
  geom_sf(data = seq_voronoi_grids[[14]], fill = NA)
p_basic +
  geom_sf(data = seq_voronoi_grids[[15]], fill = NA)
p_basic +
  geom_sf(data = seq_voronoi_grids[[20]], fill = NA)
p_basic +
  geom_sf(data = seq_voronoi_grids[[25 - 2]], fill = NA)


#' @returns Does not return the surfaces ordered correctly.
create_voronoi <- function(landscape, all_points) {
  unordered_voronoi <- st_voronoi(
    all_points %>% st_union(),
    envelope = landscape
  ) %>%
    st_collection_extract(type = "POLYGON")

  voronoi_ordering <- st_intersects(all_points, unordered_voronoi, sparse = TRUE)
  ordered_voronoi <- unordered_voronoi[unlist(voronoi_ordering, recursive = FALSE), ]

  st_intersection(ordered_voronoi, landscape)
}

#' @inheritParams pracma::poisson2disk
#'
sample_voronoi_grid <- function(x, n = 100, border_offset = 0, verbose = FALSE, ...) {
  bbox <- st_bbox(x)
  width <- bbox[3] - bbox[1]
  height <- bbox[4] - bbox[2]
  pois_points <- pracma::poisson2disk(
    n = n, a = width - border_offset, b = height - border_offset,
    ...,
    info = verbose
  )

  # TODO: Remove points that is not in x

  create_voronoi(landscape = x, all_points = all_points)
}

#'
seq_voronoi <- function(landscape, n = 100, border_offset = 0, verbose = FALSE, ...) {
  bbox <- st_bbox(landscape)
  width <- bbox[3] - bbox[1]
  height <- bbox[4] - bbox[2]
  pois_points <- pracma::poisson2disk(
    n = n, a = width - border_offset, b = height - border_offset,
    ...,
    info = verbose
  )

  # TODO: Remove points that is not in x

  all_points <- pois_points %>%
    st_multipoint(dim = 2) %>%
    st_sfc() %>%
    st_cast("POINT") %>%
    identity()

  #' sort such that they are ordered by closeness to landscape centroid
  # all_points[
  #   all_points %>%
  #     # TODO: make this point a parameter
  #     st_distance(y = st_point(c(0.5, 0.5))) %>%
  #     order(),
  # ]

  remaining_points <- seq_len(length(all_points))
  used_points <- integer()

  #' First voronoi uses three points
  all_voronoi <- list(
    create_voronoi(all_points = all_points[1:3, ], landscape = landscape)
  )
  remaining_points <- remaining_points[-c(1:3)]
  used_points <- c(used_points, 1:3)

  current_voronoi <- all_voronoi[[1]]
  repeat {
    if (length(remaining_points) == 0) {
      break
    }

    next_point_id <- sample.int(
      length(remaining_points),
      size = 1, 
      replace = FALSE
      # ,prob = {
      #   remaining_points_to_voronoi_idx <- st_intersects(all_points[remaining_points, ], current_voronoi) %>% purrr::flatten_int()
      #   weight_distance_to_centroid <- st_distance(all_points[remaining_points, ], st_centroid(current_voronoi)[remaining_points_to_voronoi_idx,], by_element = TRUE)
      #   weight_distance_to_centroid <- exp(-weight_distance_to_centroid)
      #   weight_voronoi_area <- st_area(current_voronoi)[remaining_points_to_voronoi_idx]

      #   # the `weight_distance_to_centroid` does not make sense on its own
      #   # weight_voronoi_area
      #   weight_distance_to_centroid + weight_voronoi_area
      # }
    )
    next_point <- remaining_points[next_point_id]
    used_points <- append(used_points, next_point)
    remaining_points <- remaining_points[-next_point_id]

    current_voronoi <- create_voronoi(all_points = all_points[used_points, ], landscape = landscape)
    all_voronoi[[length(all_voronoi) + 1]] <- current_voronoi
  }

  all_voronoi
}

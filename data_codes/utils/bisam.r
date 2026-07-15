bi_l_statistic = \(x, y, listw){
  xl = spdep::lag.listw(listw, x)
  yl = spdep::lag.listw(listw, x)
  xbar = mean(x, na.rm = TRUE)
  ybar = mean(y, na.rm = TRUE)
  L_xy = sum((xl - xbar) * (yl - ybar)) / sqrt(sum((x - xbar)^2) * sum((y - ybar)^2))
  return(L_xy)
}

grid = sf::st_bbox(c(xmin = -3, xmax = 3, ymin = -3, ymax = 3)) |> 
  sf::st_make_grid(
    cellsize = 1,
    square = FALSE,
    what = "polygons"
  )

centers = sf::st_centroid(grid)
coords = sf::st_coordinates(centers)
y_rounded = round(coords[, 2], 2)
sort_indices = order(-y_rounded, coords[, 1])

grid_sf = sf::st_sf(
  tibble::tibble(id = 1:length(grid)),
  geometry = grid[sort_indices, ],
  crs = NA
) |> 
  dplyr::filter(id %in% c(3:6, 10:14, 17:22, 24:30,
                          32:37, 40:44, 48:51))

# mapview::mapview(grid_sf)

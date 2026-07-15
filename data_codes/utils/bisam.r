# reference: https://doi.org/10.1007/s101090100064
bi_l_statistic = \(x, y, nb){
  listw = spdep::nb2listw(nb)
  xl = spdep::lag.listw(listw, x)
  yl = spdep::lag.listw(listw, y)
  xbar = mean(x, na.rm = TRUE)
  ybar = mean(y, na.rm = TRUE)
  L_xy = sum((xl - xbar) * (yl - ybar)) / sqrt(sum((x - xbar)^2) * sum((y - ybar)^2))
  return(L_xy)
}

# # test for the bivariate spatial association measure (L-statistic)
# grid = sf::st_bbox(c(xmin = -3, xmax = 3, ymin = -3, ymax = 3)) |> 
#   sf::st_make_grid(
#     cellsize = 1,
#     square = FALSE,
#     what = "polygons"
#   )

# centers = sf::st_centroid(grid)
# coords = sf::st_coordinates(centers)
# y_rounded = round(coords[, 2], 2)
# sort_indices = order(-y_rounded, coords[, 1])

# grid_sf = sf::st_sf(
#   tibble::tibble(id = 1:length(grid)),
#   geometry = grid[sort_indices, ],
#   crs = NA
# ) |> 
#   dplyr::filter(id %in% c(3:6, 10:14, 17:22, 24:30,
#                           32:37, 40:44, 48:51)) |> 
#   dplyr::arrange(id)

# # mapview::mapview(grid_sf)

# grid_sf$A = c(
#         1, 1, 1, 1,                  
#       1, 1, 1, 1, 1,           
#     1, 2, 2, 2, 2, 1,            
#    1, 2, 2, 2, 2, 2, 1,          
#     2, 2, 3, 3, 2, 2,             
#       2, 3, 3, 3, 2,                
#         2, 3, 3, 2                  
# )

# grid_sf$B = c(
#         1, 2, 1, 1,                
#       1, 1, 2, 1, 2,             
#     2, 2, 1, 2, 2, 2,            
#    2, 2, 2, 2, 3, 1, 1,          
#     3, 2, 3, 1, 2, 1,             
#       3, 3, 2, 2, 1,               
#         3, 3, 2, 1      
# )

# grid_sf$C = c(
#         1, 2, 1, 2,                  
#       2, 1, 2, 2, 1,               
#     1, 3, 1, 3, 1, 2,             
#    1, 2, 2, 2, 2, 3, 1,      
#     3, 2, 3, 1, 2, 1,         
#       2, 2, 2, 3, 2,               
#         1, 3, 2, 1               
# )

# nb = spdep::poly2nb(grid_sf)
# bi_l_statistic(grid_sf$A, grid_sf$B, nb)
# bi_l_statistic(grid_sf$A, grid_sf$C, nb)
# bi_l_statistic(grid_sf$B, grid_sf$C, nb)

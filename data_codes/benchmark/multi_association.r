set.seed(42)
nx = 20
ny = 20
grid_sf = sf::st_as_sf(tidyr::expand_grid(x = seq(1,nx), 
                                          y = seq(1,ny)),
                       coords = c("x", "y"))

x1 = gstat::gstat(formula = z ~ 1, dummy = TRUE, beta = 0,
                  model = gstat::vgm(psill = 1, model = "Sph", range = 5), 
                  nmax = 50) |>  
  stats::predict(newdata = grid_sf, nsim = 1) |> 
  tibble::as_tibble() |> 
  dplyr::pull(sim1)

x2 = gstat::gstat(formula = z ~ 1, dummy = TRUE, beta = 0,
                  model = gstat::vgm(psill = 2, model = "Mat", range = 3), 
                  nmax = 50) |>  
  stats::predict(newdata = grid_sf, nsim = 1) |> 
  tibble::as_tibble() |> 
  dplyr::pull(sim1)

x3 = gstat::gstat(formula = z ~ 1, dummy = TRUE, beta = 0,
                  model = gstat::vgm(psill = 3, model = "Gau", range = 1), 
                  nmax = 50) |>  
  stats::predict(newdata = grid_sf, nsim = 1) |> 
  tibble::as_tibble() |> 
  dplyr::pull(sim1)

sim = tibble::tibble(x1 = x1, 
                     x2 = x2,
                     x3 = x3) |> 
  sf::st_set_geometry(sf::st_geometry(grid_sf)) |> 
  dplyr::mutate(y1 = x1 + x2 + x3)

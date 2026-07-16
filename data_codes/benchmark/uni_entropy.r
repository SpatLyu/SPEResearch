set.seed(2026)
nx = 20; ny = 20
grid_sf = sf::st_as_sf(tidyr::expand_grid(x = seq(1,nx), 
                                          y = seq(1,ny)),
                       coords = c("x", "y"))

x1 = gstat::gstat(formula = z ~ 1, dummy = TRUE, beta = 0,
                  model = gstat::vgm(psill = 1, model = "Gau", range = 5), 
                  nmax = 50) |>  
  stats::predict(newdata = grid_sf, nsim = 1) |> 
  tibble::as_tibble() |> 
  dplyr::pull(sim1)

nb = sdsfun::spdep_nb(sf::st_geometry(grid_sf))
listw = spdep::nb2listw(nb)

sim = seq(0, 0.9, by = 0.1) |> 
  purrr::map_dfc(\(.rho) spdgp::sim_sar(rep(0, length(x1)), x1, listw, .rho)) |> 
  purrr::set_names(paste0("rho", 0:9)) |> 
  sf::st_set_geometry(sf::st_geometry(grid_sf))

spEDM::fnn(sim, "rho0", eps = stats::sd(sim$rho0), nb = nb)
spEDM::fnn(sim, "rho1", eps = stats::sd(sim$rho1), nb = nb)
spEDM::fnn(sim, "rho2", eps = stats::sd(sim$rho2), nb = nb)
spEDM::fnn(sim, "rho3", eps = stats::sd(sim$rho3), nb = nb)
spEDM::fnn(sim, "rho4", eps = stats::sd(sim$rho4), nb = nb)
spEDM::fnn(sim, "rho5", eps = stats::sd(sim$rho5), nb = nb)
spEDM::fnn(sim, "rho6", eps = stats::sd(sim$rho6), nb = nb)
spEDM::fnn(sim, "rho7", eps = stats::sd(sim$rho7), nb = nb)
spEDM::fnn(sim, "rho8", eps = stats::sd(sim$rho8), nb = nb)
spEDM::fnn(sim, "rho9", eps = stats::sd(sim$rho9), nb = nb)

source("./utils/symbolize.r")
source("./utils/infotheo.r")

pat = infosp_symbolize(sim, paste0("rho", 0:9), E = 8, nb = nb)
pat[1:5,]

apply(pat, 2, infosp_entropy)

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
                          32:37, 40:44, 48:51)) |> 
  dplyr::arrange(id)

# mapview::mapview(grid_sf)

grid_sf$A = c(
        1, 1, 1, 1,                  
      1, 1, 1, 1, 1,           
    1, 2, 2, 2, 2, 1,            
   1, 2, 2, 2, 2, 2, 1,          
    2, 2, 3, 3, 2, 2,             
      2, 3, 3, 3, 2,                
        2, 3, 3, 2                  
)

grid_sf$B = c(
        1, 2, 1, 1,                
      1, 1, 2, 1, 2,             
    2, 2, 1, 2, 2, 2,            
   2, 2, 2, 2, 3, 1, 1,          
    3, 2, 3, 1, 2, 1,             
      3, 3, 2, 2, 1,               
        3, 3, 2, 1      
)

grid_sf$C = c(
        1, 2, 1, 2,                  
      2, 1, 2, 2, 1,               
    1, 3, 1, 3, 1, 2,             
   1, 2, 2, 2, 2, 3, 1,      
    3, 2, 3, 1, 2, 1,         
      2, 2, 2, 3, 2,               
        1, 3, 2, 1               
)

nb = spdep::poly2nb(grid_sf)

spEDM::fnn(grid_sf, "A", eps = stats::sd(grid_sf$A), nb = nb)
spEDM::fnn(grid_sf, "B", eps = stats::sd(grid_sf$B), nb = nb)
spEDM::fnn(grid_sf, "C", eps = stats::sd(grid_sf$C), nb = nb)

source("./utils/symbolize.r")
source("./utils/infotheo.r")

pat = infosp_symbolize(grid_sf, c("A", "B", "C"), E = 3, nb = nb)
pat[1:5,]

apply(pat, 2, infosp_entropy)

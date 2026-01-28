library(spdgp)

set.seed(42)

n = 64
grid_sf = sf::st_as_sf(tidyr::expand_grid(x = seq(1,sqrt(n) + 1), 
                                          y = seq(1,sqrt(n) + 1)),
                       coords = c("x", "y")) |> 
  sf::st_make_grid(cellsize = 1)
plot(grid_sf)
nb = sdsfun::spdep_nb(grid_sf)
listw = spdep::nb2listw(nb)

# simulate error 
u = spdgp::make_error(n, method = "normal")
# simulate x values based on uniform distribution
x = spdgp::make_x(n, method = "uniform")
# create x's according to an intercept and beta value
x_beta = spdgp::make_xb(x, c(1, 5))
# simulate y from error and the x_beta
y = spdgp::sim_sar(u, x_beta, listw, rho = 0.5)

spdep::listw2mat(listw)

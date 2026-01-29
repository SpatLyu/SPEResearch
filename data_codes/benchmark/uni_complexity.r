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

sim = seq(0.05,0.8,by = 0.15) |> 
  purrr::map_dfc(\(.r) spdgp::sim_sar(u, x_beta, listw, rho = .r)) |> 
  purrr::set_names(paste0("rho",1:6)) |> 
  sf::st_set_geometry(grid_sf)
plot(sim)

source("./utils/symbolize.r")
source("./utils/infotheo.r")

spEDM::fnn(sim,"rho1",eps = stats::sd(sim$rho1))
spEDM::fnn(sim,"rho2",eps = stats::sd(sim$rho2))
spEDM::fnn(sim,"rho3",eps = stats::sd(sim$rho3))
spEDM::fnn(sim,"rho4",eps = stats::sd(sim$rho4))
spEDM::fnn(sim,"rho5",eps = stats::sd(sim$rho5))
spEDM::fnn(sim,"rho6",eps = stats::sd(sim$rho6))

pat = infosp_symbolize(sim,
                       paste0("rho",1:6),
                       E = 5)
pat
apply(pat,2,infosp_entropy)

get_h_range = \(N,E,base = 2) c(0,log(min(N,3^(E-1)),base = base))

get_h_range(64,5)

apply(pat,2,infosp_entropy) / 6

sdsfun::moran_test(sim)

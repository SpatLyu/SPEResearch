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

spEDM::fnn(sim,"rho0",eps = stats::sd(sim$rho0))
spEDM::fnn(sim,"rho1",eps = stats::sd(sim$rho1))
spEDM::fnn(sim,"rho2",eps = stats::sd(sim$rho2))
spEDM::fnn(sim,"rho3",eps = stats::sd(sim$rho3))
spEDM::fnn(sim,"rho4",eps = stats::sd(sim$rho4))
spEDM::fnn(sim,"rho9",eps = stats::sd(sim$rho9))

source("./utils/symbolize.r")
source("./utils/infotheo.r")
source("./utils/bootstrap.r")
source("./utils/naturedetector.r")

vars = paste0("x",1:3)
var_indices_combn = utils::combn(1:3,2,simplify = FALSE)
var_combn = purrr::map_chr(var_indices_combn,
                           \(.l) paste(vars[.l[1]],"-",vars[.l[2]]))

pat = infosp_symbolize(sim, paste0("rho", 0:9), E = 5)
pat[1:5,]


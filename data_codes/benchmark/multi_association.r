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
x2 = 0.8*x1 + 0.2*x2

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
  dplyr::mutate(y1 = 0.6*x1 + 0.6*x3 + rnorm(nx*ny,sd = 0.1),
                y2 = sin(2*pi*x1) + 0.5*x2^2 + rnorm(nx*ny,sd = 0.1))

plot(sim)

spEDM::fnn(sim,"x1",eps = stats::sd(sim$x1))
spEDM::fnn(sim,"x2",eps = stats::sd(sim$x2))
spEDM::fnn(sim,"x3",eps = stats::sd(sim$x3))
spEDM::fnn(sim,"y1",eps = stats::sd(sim$y1))
spEDM::fnn(sim,"y2",eps = stats::sd(sim$y2))

source("./utils/symbolize.r")
source("./utils/infotheo.r")

pat = infosp_symbolize(sim,
                       c("x1","x2","x3","y1","y2"),
                       E = 5)
pat

infosp_cmi(pat,4,1,c(2,3))
infosp_cmi(pat,4,2,c(1,3))
purrr::map_dbl(1:3,\(.i) infosp_mi(pat,.i,4))
purrr::map_dbl(1:3,\(.i) infosp_mi(pat,.i,5))
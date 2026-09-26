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

median_symbolize_vector = \(vec, nb){
  m = median(vec, na.rm = TRUE)
  sym_vecs = rep(NA, length(vec))
  for (i in seq_along(vec)) {
    if (is.na(vec[i])) next
    neighbor_vals = vec[unique(nb[[i]])]
    sym_vecs[i] = sum(
      (neighbor_vals[!is.na(neighbor_vals)] >= m) == (vec[i] >= m), 
      na.rm = TRUE)
  }
  return(sym_vecs)
}

sym_p = sim |> 
  sf::st_drop_geometry() |> 
  apply(2, \(.x) median_symbolize_vector(.x, nb = nb))

disc_p = sim |> 
  sf::st_drop_geometry() |> 
  apply(2, \(.x) sdsfun::discretize_vector(.x, n = 10, method = "natural"))

boltzmann_ent = sim |> 
  sf::st_drop_geometry() |> 
  purrr::map(\(.z) {
    terra::rast(sdsfun:::Tbl2Mat(sdsfun::sf_coordinates(grid_sf), .z)$z_attrs_matrix)
  }) |> 
  terra::rast() |> 
  bespatial::bes_g_cushman(1000,independent = TRUE)

uni_entropy = tibble::tibble(rho = seq(0, 0.9, by = 0.1),
                             spe = apply(pat, 2, infosp_entropy),
                             syme = apply(sym_p, 2, infosp_entropy),
                             disce = apply(disc_p, 2, infosp_entropy),
                             be = dplyr::pull(boltzmann_ent, value))
uni_entropy

readr::write_rds(uni_entropy, "./benchmark/uni_entropy.rds")

readr::read_rds("./benchmark/uni_entropy.rds") |> 
  knitr::kable(digits = 4)

readr::read_rds("./benchmark/uni_entropy.rds") |> 
  apply(2, range)

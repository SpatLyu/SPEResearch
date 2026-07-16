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
  sym_vecs = vector("numeric", length(vec))
  for (i in seq_along(vec)) {
    neighbor_vals = vec[nb[[i]]]
    m = median(neighbor_vals, na.rm = TRUE)
    sym_vecs[i] = sum(neighbor_vals[!is.na(neighbor_vals)] >= m, na.rm = TRUE)
  }
  return(sym_vecs)
}

sym_p = terra::focal(ntl, w = matrix(1, 7, 7), 
                     fun = \(x) {
                        if (all(is.na(x))) return(NA)
                        m = median(x, na.rm = TRUE)
                        sum(x[!is.na(x)] >= m, na.rm = TRUE)
                      }, fillvalue = 0) |>
  terra::values(dataframe = TRUE)

sym_p = terra::focal(ntl, w = matrix(1, 7, 7), 
                     fun = \(x) {
                        if (all(is.na(x))) return(NA)
                        m = median(x, na.rm = TRUE)
                        sum(x[!is.na(x)] >= m, na.rm = TRUE)
                      }, fillvalue = 0) |>
  terra::values(dataframe = TRUE)

disc_p = purrr::map(seq_len(terra::nlyr(ntl)),
                    \(.i) sdsfun::discretize_vector(
                            terra::values(ntl[[.i]],mat = TRUE)[,1,drop = TRUE],
                            n = 10, method = "natural"
                          )) |> 
  do.call(cbind,args = _)

ens = apply(pat, 2, infosp_entropy)
round(ens, 4)

readr::write_rds(ens, "./benchmark/uni_entropy.rds")

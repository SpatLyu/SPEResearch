source("./utils/symbolize.r")
source("./utils/infotheo.r")
source("./utils/bootstrap.r")
source("./utils/naturedetector.r")

hale = readr::read_csv("./cases/new/hale.csv") |> 
  sf::st_as_sf(coords = c("lon","lat"), crs = 4326)
nb = spdep::read.gal("./cases/new/hale_nb.gal")

spEDM::fnn(hale, "hale", E = 1:10, eps = stats::sd(hale$hale), nb = nb)
spEDM::fnn(hale, "eco", E = 1:10, eps = stats::sd(hale$eco), nb = nb)
spEDM::fnn(hale, "env", E = 1:10, eps = stats::sd(hale$env), nb = nb)
spEDM::fnn(hale, "soc", E = 1:10, eps = stats::sd(hale$soc), nb = nb)

vars = c("hale", "eco", "env", "soc")

pat = infosp_symbolize(hale, vars, E = 6)
pat[1:5,]
apply(pat, 2, infosp_entropy)

patterns = 2:4 |> 
  purrr::map(\(.i) gen_pat_matrix(pat,1,.i)) |> 
  purrr::set_names(paste(vars[1],"-",vars[2:4]))

signal_g = 2:4 |> 
  purrr::map_dfr(\(.i) detect_nature_global(pat, 1, .i, normalize = F)) |> 
  dplyr::mutate(var = paste(vars[1],"-",vars[2:4]),
                signal = dplyr::if_else(
                  pro_p >= inh_p, 1, -1
                ))

cor_g = hale |> 
  sf::st_drop_geometry() |> 
  psych::corr.test() |> 
  purrr::pluck("r") |> 
  as.data.frame() |> 
  tibble::rownames_to_column("var1") |> 
  tidyr::pivot_longer(-1,names_to = "var2",values_to = "cor") |> 
  dplyr::filter(var1 != var2) |> 
  dplyr::distinct(cor,.keep_all = TRUE) |> 
  dplyr::mutate(var = paste0(var1," - ",var2)) |> 
  dplyr::select(var,cor)

asso_g = tibble::tibble(var = paste(vars[1],"-",vars[2:4]),
                        mi = purrr::map_dbl(2:4,
                                            \(.i) infosp_mi(pat, 1, .i, normalize = F)),
                        # asso = asso_real,
                        # asso_sig = purrr::map(boots, \(.b) .b >= asso_real) |> 
                        #             do.call(rbind, args = _) |> 
                        #             apply(2, \(.x) (1 + sum(.x,na.rm = TRUE)) / (length(.x) + 1)),
                        asso = purrr::map_dbl(2:4,
                                              \(.i) infosp_mi(pat, 1, .i, normalize = T))) |> 
        dplyr::left_join(cor_g, by = "var") |> 
        dplyr::left_join(signal_g, by = "var") |>
        dplyr::mutate(asso = asso * signal,
                      var = forcats::fct_relevel(var, paste(vars[1],"-",vars[2:4])))

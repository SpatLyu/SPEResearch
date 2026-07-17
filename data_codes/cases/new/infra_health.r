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

#-----------------------------------------------------------------------------#
#------            Determining optimal embedding dimension              ------#
#-----------------------------------------------------------------------------#

spEDM::fnn(hale,"hale",E = 1:10,eps = stats::sd(hale$hale),nb = nb)

s1 = spEDM::simplex(hale,"eco","eco",E = 5:10,k = 12,tau = 1,nb = nb)
s2 = spEDM::simplex(hale,"soc","soc",E = 5:10,k = 12,tau = 1,nb = nb)
s3 = spEDM::simplex(hale,"env","env",E = 5:10,k = 12,tau = 1,nb = nb)
s4 = spEDM::simplex(hale,"hale","hale",E = 5:10,k = 12,tau = 1,nb = nb)
list(s1,s2,s3,s4)

if (!requireNamespace("purrr")) install.packages("purrr")

simplex_df = purrr::map2_dfr(list(s1,s2,s3,s4), c("eco","soc","env","hale"),
                             \(.list,.name) dplyr::mutate(.list$xmap,variable = .name))
ggplot2::ggplot(data = simplex_df) +
  ggplot2::geom_line(ggplot2::aes(x = E, y = rho, color = variable))

#-----------------------------------------------------------------------------#
#------      Economic infrastructure access and health disparities      ------#
#-----------------------------------------------------------------------------#

eco_health = spEDM::scpcm(hale, "eco", "hale", c("soc","env"), E = c(7,6,8,10), 
                          k = 12, libsizes = seq(5,145,5), nb = nb)
eco_health
readr::write_rds(eco_health,paste0(case_dir,'eco_health.rds'))

#-----------------------------------------------------------------------------#
#------        Social infrastructure access and health disparities      ------#
#-----------------------------------------------------------------------------#

soc_health = spEDM::scpcm(hale, "soc", "hale", c("eco","env"), E = c(8,6,7,10),
                          k = 12, libsizes = seq(5,145,5), nb = nb)
soc_health
readr::write_rds(soc_health,paste0(case_dir,'soc_health.rds'))

#-----------------------------------------------------------------------------#
#------   Environmental infrastructure access and health disparities    ------#
#-----------------------------------------------------------------------------#

env_health = spEDM::scpcm(hale, "env", "hale", c("eco","soc"), E = c(10,6,7,8),
                          k = 12, libsizes = seq(5,145,5), nb = nb)
env_health
readr::write_rds(env_health,paste0(case_dir,'env_health.rds'))

#-----------------------------------------------------------------------------#
#------        Store cross mapping skill at maximum library size        ------#
#-----------------------------------------------------------------------------#

if (!requireNamespace("dplyr")) install.packages("dplyr")
if (!requireNamespace("tibble")) install.packages("tibble")
if (!requireNamespace("writexl")) install.packages("writexl")

mcm = list(eco_health,soc_health,env_health) |> 
  purrr::map_dfr(\(.g) {
    maximum_df = dplyr::slice_tail(.g$xmap,n = 1)
    tibble::tibble(
      cause = .g$varname[1:2],
      effect = rev(.g$varname[1:2]),
      cf = c(maximum_df$y_xmap_x_mean,maximum_df$x_xmap_y_mean),
      sig = c(maximum_df$y_xmap_x_sig,maximum_df$x_xmap_y_sig)
    )
  })

pcm = list(eco_health,soc_health,env_health) |> 
  purrr::map_dfr(\(.g) {
    maximum_df = dplyr::slice_tail(.g$pxmap,n = 1)
    tibble::tibble(
      cause = .g$varname[1:2],
      effect = rev(.g$varname[1:2]),
      conds = paste(.g$varname[-1:-2],collapse = ","),
      cf = c(maximum_df$y_xmap_x_mean,maximum_df$x_xmap_y_mean),
      sig = c(maximum_df$y_xmap_x_sig,maximum_df$x_xmap_y_sig)
    )
  })
  
writexl::write_xlsx(list("GCCM" = mcm, "SCPCM" = pcm),
                    paste0(case_dir,'infra_health_crossmapping.xlsx'))

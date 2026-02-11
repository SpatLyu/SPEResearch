source("./utils/symbolize.r")
source("./utils/infotheo.r")
source("./utils/naturedetector.r")

colu = system.file("case/columbus.gpkg",package="spEDM") |> 
  sf::read_sf() |> 
  dplyr::select(hoval,inc,crime)
plot(colu)

map_colu = tmap::tm_shape(colu) +
  tmap::tm_polygons(
    fill = c("hoval", "inc", "crime"), col = "grey40",
    fill.scale = tmap::tm_scale(values = "-matplotlib.rd_yl_bu",
                                n = 5, style = "jenks"),
    fill.legend = tmap::tm_legend(title = "")
  ) +
  tmap::tm_layout(
    panel.label.size = 2.85,
    legend.text.size = 1.75
  )
tmap::tmap_save(map_colu,"./cases/hoval/hoval_map.png",
                width = 6.5, height = 9.05,dpi = 300)

spEDM::fnn(colu,"hoval",eps = stats::sd(colu$hoval))
spEDM::fnn(colu,"inc",eps = stats::sd(colu$inc))
spEDM::fnn(colu,"crime",eps = stats::sd(colu$crime))

pat = infosp_symbolize(colu,
                       c("hoval","inc","crime"),
                       E = 5)
pat

apply(pat,2,infosp_entropy)

detect_nature_global(pat,1,2,normalize = F)
detect_nature_global(pat,1,3,normalize = F)
detect_nature_global(pat,2,3,normalize = F)
gen_pat_matrix(pat,1,2)

infosp_ce(pat,1,2,normalize = T)
infosp_ce(pat,1,3,normalize = T)

infosp_mi(pat,1,2)
infosp_mi(pat,1,2,normalize = T)
infosp_lmi(pat,1,2)

infosp_mi(pat,1,3)
infosp_mi(pat,1,3,normalize = T)
infosp_lmi(pat,1,3)

infosp_cmi(pat,1,2,3)
infosp_cmi(pat,1,2,3,normalize = T)
infosp_lcmi(pat,1,2,3)
infosp_cmi(pat,1,3,2)
infosp_cmi(pat,1,3,2,normalize = T)
infosp_cmi(pat,2,3,1)

colu_df = sf::st_drop_geometry(colu)
psych::corr.test(colu_df)
ppcor::pcor(colu_df)

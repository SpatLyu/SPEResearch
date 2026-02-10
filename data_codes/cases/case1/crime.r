source("./utils/symbolize.r")
source("./utils/infotheo.r")
source("./utils/naturedetector.r")

columbus = sf::read_sf(system.file("case/columbus.gpkg",package="spEDM"))

spEDM::fnn(columbus,"hoval",eps = stats::sd(columbus$hoval))
spEDM::fnn(columbus,"inc",eps = stats::sd(columbus$inc))
spEDM::fnn(columbus,"crime",eps = stats::sd(columbus$crime))

pat = infosp_symbolize(columbus,
                       c("hoval","inc","crime"),
                       E = 5)
pat

apply(pat,2,infosp_entropy)

detect_nature_global(pat,1,2,normalize = F)
detect_nature_global(pat,1,3,normalize = F)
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

colu_df = sf::st_drop_geometry(columbus)[,c("hoval","inc","crime"),drop = FALSE]
psych::corr.test(colu_df)
ppcor::pcor(colu_df)

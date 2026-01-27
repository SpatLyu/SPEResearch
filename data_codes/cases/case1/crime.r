source("./utils/symbolize.r")
source("./utils/infotheo.r")

econineq = sf::read_sf(system.file('extdata/econineq.gpkg',package = 'geocomplexity'))


cinc = sf::read_sf(system.file("extdata/cinc.gpkg",package = "sshicm"))

columbus = sf::read_sf(system.file("case/columbus.gpkg",package="spEDM"))

spEDM::fnn(columbus,"hoval",)
pat = infosp_symbolize(columbus,
                       c("hoval","inc","crime"),
                       E = 7)

pat[,1]
pat[,2]

apply(pat,2,infosp_entropy)

infosp_ce(pat,1,2)
infosp_ce(pat,1,3)

infosp_mi(pat,1,2)
infosp_lmi(pat,1,2)

infosp_mi(pat,1,3)
infosp_lmi(pat,1,3)

infosp_cmi(pat,1,2,3)
infosp_lcmi(pat,1,2,3)
infosp_cmi(pat,1,3,2)
infosp_cmi(pat,2,3,1)

colu_df = sf::st_drop_geometry(columbus)[,c("hoval","inc","crime"),drop = FALSE]
psych::corr.test(colu_df)
ppcor::pcor(colu_df)

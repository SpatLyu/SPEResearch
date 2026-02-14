source("./utils/symbolize.r")
source("./utils/infotheo.r")
source("./utils/naturedetector.r")

npp = terra::rast(system.file("case/npp.tif",package="spEDM"))

pat = infosp_symbolize(npp,
                       names(npp),
                       E = 10)

apply(pat,2,infosp_entropy)
detect_nature_global(pat,1,3)

asso_l = npp[[1:2]]
asso_l[[1]] = infosp_lmi(pat,1,2)
asso_l[[2]] = infosp_lmi(pat,1,3)
names(asso_l) = paste0(c("pre","tem")," - ", "npp")
terra::plot(asso_l)

infosp_ce(pat,1,2)
infosp_ce(pat,1,3)
infosp_ce(pat,1,4)
infosp_ce(pat,1,5)

infosp_cmi(pat,1,2,3:5)
infosp_cmi(pat,1,3,c(2,4,5))
infosp_cmi(pat,1,4,c(2,3,5))

infosp_cmi(pat,1,c(2,3),c(4,5))

npp_df = terra::as.data.frame(npp,na.rm = TRUE)
psych::corr.test(npp_df)
ppcor::pcor(npp_df)

source("./utils/symbolize.r")
source("./utils/infotheo.r")

columbus = sf::read_sf(system.file("case/columbus.gpkg",package="spEDM"))

pat = infosp_symbolize(columbus,
                       c("hoval","inc","crime"),
                       E = 7)

Mh = spEDM::embedded(columbus,"hoval",E = 7)
Mi = spEDM::embedded(columbus,"inc",E = 7)
Mc = spEDM::embedded(columbus,"crime",E = 7)

Ph = infosp_symbolize(Mh)
Pi = infosp_symbolize(Mi)
Pc = infosp_symbolize(Mc)

infosp_entropy(Ph)

table(Ph,useNA = "no") / sum(!is.na(Ph))
table(Pi,useNA = "no") / sum(!is.na(Pi))
table(Pc,useNA = "no") / sum(!is.na(Pc))

infotheo::entropy(Ph[which(!is.na(Ph))])
infotheo::entropy(Pi[which(!is.na(Pi))])
infotheo::entropy(Pc[which(!is.na(Pc))])

infotheo::multiinformation(cbind())

infotheo::mutinformation(Ph[which(!is.na(Ph))],Pi[which(!is.na(Pi))])
infotheo::mutinformation(Pc[which(!is.na(Pc))],Pi[which(!is.na(Pi))])
infotheo::mutinformation(Ph[which(!is.na(Ph))],Pc[which(!is.na(Pc))])

cor.test(columbus$hoval,columbus$inc)
cor.test(columbus$crime,columbus$inc)
cor.test(columbus$hoval,columbus$crime)
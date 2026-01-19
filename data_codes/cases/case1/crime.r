columbus = sf::read_sf(system.file("case/columbus.gpkg",package="spEDM"))

Mh = spEDM::embedded(columbus,"hoval",E = 7)
Mi = spEDM::embedded(columbus,"inc",E = 7)
Mc = spEDM::embedded(columbus,"crime",E = 7)

Sh = t(apply(Mh, 1, diff))
Si = t(apply(Mi, 1, diff))
Sc = t(apply(Mc, 1, diff))

GenSymbolicPatterns = \(v){
  if (all(!is.na(v))) {
    res = ifelse(v > 0,
                 rep(3,length(v)),
                 ifelse(v < 0, rep(1,length(v)), rep(2,length(v))))
    return(paste0(res,collapse = ""))
  } else {
    return(NA)
  }
}

Ph = apply(Sh, 1, GenSymbolicPatterns)
Pi = apply(Si, 1, GenSymbolicPatterns)
Pc = apply(Sc, 1, GenSymbolicPatterns)

table(Ph,useNA = "no") / sum(!is.na(Ph))
table(Pi,useNA = "no") / sum(!is.na(Pi))
table(Pc,useNA = "no") / sum(!is.na(Pc))

infotheo::entropy(Ph[which(!is.na(Ph))])
infotheo::entropy(Pi[which(!is.na(Pi))])
infotheo::entropy(Pc[which(!is.na(Pc))])

infotheo::mutinformation(Ph[which(!is.na(Ph))],Pi[which(!is.na(Pi))])
infotheo::mutinformation(Pc[which(!is.na(Pc))],Pi[which(!is.na(Pi))])
infotheo::mutinformation(Ph[which(!is.na(Ph))],Pc[which(!is.na(Pc))])

cor.test(columbus$hoval,columbus$inc)
cor.test(columbus$crime,columbus$inc)
cor.test(columbus$hoval,columbus$crime)
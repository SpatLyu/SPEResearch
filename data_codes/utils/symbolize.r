infosp_symbolize = \(Mx){
  Sx = t(apply(Mx, 1, diff))
  Px = apply(Sx, 1, \(v){
    if (all(!is.na(v))) {
      res = ifelse(v > 0,
                  rep(3,length(v)),
                  ifelse(v < 0, rep(1,length(v)), rep(2,length(v))))
      return(paste0(res,collapse = ""))
    } else {
      return(NA)
    }
  })
  return(Px)
}

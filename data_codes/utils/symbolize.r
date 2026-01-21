manifold_symbolize = \(Mx){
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

infosp_symbolize = \(data,vars,E = 3,tau = 1, style = 1, nb = NULL){
  if (inherits(data,"sf")){
    suppressMessages({
      pat = purrr::map_dfc(vars, \(.v){
        M = spEDM::embedded(data,.v,E = E,tau = tau,style = style,nb = nb)
        return(manifold_symbolize(M))
      }) |> 
        purrr::set_names(vars)
    })
  } else {
    suppressMessages({
      pat = purrr::map_dfc(vars, \(.v){
        M = spEDM::embedded(data,.v,E = E,tau = tau,style = style)
        return(manifold_symbolize(M))
      }) |> 
        purrr::set_names(vars)
    })
  }
  return(as.matrix(pat))
}

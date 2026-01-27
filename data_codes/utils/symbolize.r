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
  E = rep_len(E,length(vars))
  tau = rep_len(tau,length(vars))
  style = rep_len(style,length(vars))
  if (inherits(data,"sf")){
    suppressMessages({
      pat = purrr::map_dfc(seq_along(vars), \(.i){
        M = spEDM::embedded(data,vars[.i],E = E[.i],tau = tau[.i],
                            style = style[.i],nb = nb)
        return(manifold_symbolize(M))
      }) |> 
        purrr::set_names(vars)
    })
  } else {
    suppressMessages({
      pat = purrr::map_dfc(seq_along(vars), \(.i){
        M = spEDM::embedded(data,vars[.i],E = E[.i],
                            tau = tau[.i],style = style[.i])
        return(manifold_symbolize(M))
      }) |> 
        purrr::set_names(vars)
    })
  }
  return(as.matrix(pat))
}

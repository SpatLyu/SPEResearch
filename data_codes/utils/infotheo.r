infosp_entropy = \(v,base = 2,normalize = FALSE){
  v = v[which(!is.na(v))]
  if (length(v) <= 0) return(NA)
  p = table(v) / length(v)
  h = -sum(p*log(p,base))
  if (normalize) h = h / log(min(length(v),3^nchar(v[0])),base)
  return(h)
}

infosp_je = \(m,target,base = 2,normalize = FALSE){
  m = m[apply(m,1,\(.x) all(!is.na(.x))),,drop = FALSE]
  if (nrow(m) <= 0) return(NA)
  target = unique(target[target > 0 & target <= ncol(m)])
  v = apply(m[,target,drop = FALSE],1,\(.x) paste0(.x,collapse = "-"))
  p = table(v) / length(v)
  h = -sum(p*log(p,base))
  if (normalize) {
    sum_h = sum(apply(m[,target,drop = FALSE],2,infosp_entropy),na.rm = TRUE)
    h = h / sum_h
  } 
  return(h)
}

infosp_ce = \(m,target,conds,base = 2,normalize = FALSE){
  m = m[apply(m,1,\(.x) all(!is.na(.x))),,drop = FALSE]
  if (nrow(m) <= 0) return(NA)
  h = infosp_je(m,c(conds,target),base) - infosp_je(m,conds,base)
  if (normalize) h = h / infosp_je(m,target,base)
  return(h)
}

infosp_mi = \(m,target,interact,base = 2,normalize = FALSE){
  m = m[apply(m,1,\(.x) all(!is.na(.x))),,drop = FALSE]
  if (nrow(m) <= 0) return(NA)
  target = unique(target[target > 0 & target <= ncol(m)])
  interact = unique(interact[interact > 0 & interact <= ncol(m)])
  h_x = infosp_je(m,target,base)   # H(X)
  h_y = infosp_je(m,interact,base) # H(Y)
  h_xy = infosp_je(m,c(target,interact),base) # H(X,Y)
  h = h_x + h_y - h_xy
  if (normalize) h = h / min(h_x,h_y)
  return(h)
}

infosp_cmi = \(m,target,interact,conds,base = 2,normalize = FALSE){
  m = m[apply(m,1,\(.x) all(!is.na(.x))),,drop = FALSE]
  if (nrow(m) <= 0) return(NA)
  h_xz = infosp_je(m,c(conds,target),base)   # H(X,Z)
  h_yz = infosp_je(m,c(conds,interact),base) # H(Y,Z)
  h_z = infosp_je(m,conds,base)              # H(Z)
  h_xyz = infosp_je(m,c(conds,target,interact),base) # H(X,Y,Z)
  h = h_xz + h_yz - h_z - h_xyz
  if (normalize) {
    hx_z = h_xz - h_z  # H(X|Z)
    hy_z = h_yz - h_z  # H(Y|Z)
    # if (min(hx_z, hy_z) <= .Machine$double.eps) return(NA)
    h = h / min(hx_z, hy_z)
  }
  return(h)
}

infosp_lmi = \(m,target,interact,base = 2) {
  lmi = rep(NA,nrow(m))
  nonan = apply(m,1,\(.x) all(!is.na(.x)))
  m = m[nonan,,drop = FALSE]
  if (nrow(m) <= 0) return(lmi)
  lmi[nonan] = 0
  target = unique(target[target > 0 & target <= ncol(m)])
  interact = unique(interact[interact > 0 & interact <= ncol(m)])
  joint_state = apply(m[,c(target,interact),drop = FALSE],1,\(.x) paste0(.x,collapse = "-"))
  state_x = apply(m[,target,drop = FALSE],1,\(.x) paste0(.x,collapse = "-"))
  state_y = apply(m[,interact,drop = FALSE],1,\(.x) paste0(.x,collapse = "-"))
  p_joint = table(joint_state) / length(joint_state)
  p_x = table(state_x) / length(state_x)
  p_y = table(state_y) / length(state_y)
  prob_joint = p_joint[joint_state]
  prob_x = p_x[state_x]
  prob_y = p_y[state_y]
  valid = prob_joint > 0 & prob_x > 0 & prob_y > 0
  lmi[nonan[valid]] = log(prob_joint[valid]/(prob_x[valid]*prob_y[valid]),base = base)
  return(lmi)
}

infosp_lcmi = \(m,target,interact,conds,base = 2) {
  lcmi = rep(NA,nrow(m))
  nonan = apply(m,1,\(.x) all(!is.na(.x)))
  m = m[nonan,,drop = FALSE]
  if (nrow(m) <= 0) return(lcmi)
  lcmi[nonan] = 0
  target = unique(target[target > 0 & target <= ncol(m)])
  interact = unique(interact[interact > 0 & interact <= ncol(m)])
  conds = unique(conds[conds > 0 & conds <= ncol(m)])
  state_xyz = apply(m[, c(target, interact, conds), drop = FALSE], 1, \(.x) paste0(.x,collapse = "-"))
  state_xz  = apply(m[, c(target, conds),           drop = FALSE], 1, \(.x) paste0(.x,collapse = "-"))
  state_yz  = apply(m[, c(interact, conds),         drop = FALSE], 1, \(.x) paste0(.x,collapse = "-"))
  state_z   = apply(m[, conds,                      drop = FALSE], 1, \(.x) paste0(.x,collapse = "-"))
  p_xyz = table(state_xyz) / length(state_xyz)
  p_xz  = table(state_xz)  / length(state_xz)
  p_yz  = table(state_yz)  / length(state_yz)
  p_z   = table(state_z)   / length(state_z)
  prob_xyz = p_xyz[state_xyz]
  prob_xz  = p_xz[state_xz]
  prob_yz  = p_yz[state_yz]
  prob_z   = p_z[state_z]
  valid = prob_xyz > 0 & prob_xz > 0 & prob_yz > 0 & prob_z > 0
  lcmi[nonan[valid]] = log(
    (prob_xyz[valid] * prob_z[valid]) /
    (prob_xz[valid] * prob_yz[valid]),
    base = base
  )
  return(lcmi)
}

infosp_entropy = \(v,base = 2){
  v = v[which(!is.na(v))]
  if (length(v) <= 0) return(NA)
  p = table(v) / length(v)
  h = -sum(p*log(p,base))
  return(h)
}

infosp_je = \(m,target,base = 2){
  m = m[apply(m,1,\(.x) all(!is.na(.x))),]
  if (nrow(m) <= 0) return(NA)
  target = unique(target[target > 0 & target <= ncol(m)])
  v = apply(m[,target,drop = FALSE],1,\(.x) paste0(.x,collapse = ""))
  p = table(v) / length(v)
  h = -sum(p*log(p,base))
  return(h)
}

infosp_ce = \(m,target,conds,base = 2){
  m = m[apply(m,1,\(.x) all(!is.na(.x))),]
  if (nrow(m) <= 0) return(NA)
  h = infosp_je(m,c(conds,target),base) - infosp_je(m,conds,base)
  return(h)
}

infosp_mi = \(m,target,base = 2){
  m = m[apply(m,1,\(.x) all(!is.na(.x))),]
  if (nrow(m) <= 0) return(NA)
  target = unique(target[target > 0 & target <= ncol(m)])
  sum_h = sum(apply(m[,target,drop = FALSE], 2,
                    \(.x) infosp_entropy(.x,base = base)), na.rm = TRUE)
  h = sum_h - infosp_je(m,target,base)
  return(h)
}

infosp_cmi = \(m,target,interact,conds,base = 2){
  m = m[apply(m,1,\(.x) all(!is.na(.x))),]
  if (nrow(m) <= 0) return(NA)
  h = infosp_je(m,c(conds,target),base) +
      infosp_je(m,c(conds,interact),base) -
      infosp_je(m,conds,base) -
      infosp_je(m,c(conds,target,interact),base)
  return(h)
}

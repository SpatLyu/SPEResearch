infosp_entropy = \(v,base = 2){
  v = v[which(!is.na(v))]
  if (length(v) < 0) return(NA)
  p = table(v) / length(v)
  h = -sum(p*log(p,base))
  return(h)
}
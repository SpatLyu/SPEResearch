get_opposite_pat = \(p) {
  if (is.na(p)) return(p);
  opp = vector("character",nchar(p))
  for (i in seq_along(opp)) {
    opp[i] = switch(
      substr(p, i, i),
      "1" = "3",
      "2" = "2",
      "3" = "1"
    )
  }
  return(paste(opp,collapse = ""))
}

gen_pat_matrix = \(pat,source,target) {
  px = pat[,source,drop = TRUE]
  py = pat[,target,drop = TRUE]
  ps = unique(c(px,py))
  ps = sort(unique(c(ps,sapply(ps,get_opposite_pat,USE.NAMES = FALSE))))
  ps = ps[which(!is.na(ps))]
  pt = matrix(NA,
              nrow = length(ps),
              ncol = length(ps),
              dimnames = list(ps,ps))
  for (i in seq_along(px)) {
    if (is.na(px[i]) || is.na(py[i])) next;

    if (is.na(pt[px[i],py[i]])) {
      pt[px[i],py[i]] = 1
    } else {
      pt[px[i],py[i]] = pt[px[i],py[i]] + 1
    }
  }
  return(pt)
}

detect_nature_global = \(pat,source,target){
  m = gen_pat_matrix(pat,source,target)
  n_row = nrow(m)
  n_col = ncol(m)
  rows = row(m)
  cols = col(m)
  on_main = rows == cols
  on_anti = rows + cols == n_col + 1
  off_elements = !(on_main | on_anti)
  pos = ifelse(any(!is.na(m[on_main])),mean(m[on_main],na.rm = TRUE),0)
  neg = ifelse(any(!is.na(m[on_anti])),mean(m[on_anti],na.rm = TRUE),0)
  dark = ifelse(any(!is.na(m[off_elements])),mean(m[off_elements],na.rm = TRUE),0)
  return(c("pos" = pos, "neg" = neg, "dark" = dark))
}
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

count_match_pat = \(p1,p2) {
  if (nchar(p1) != nchar(p2)) stop("Embedding dimensions must match")
  m = nm = 0
  total = nchar(p1)
  for (i in seq_len(total)) {
    if (substr(p1, i, i) == substr(p2, i, i)) {
      m = m + 1
    } else if (substr(p1, i, i) == "1" & substr(p2, i, i) == "3") {
      nm = nm + 1
    } else if (substr(p1, i, i) == "3" & substr(p2, i, i) == "1") {
      nm = nm + 1
    }
  }
  return(c("pro_p" = m/total, "inh_p" = nm/total))
}

gen_pat_matrix = \(pat,target,interact) {
  pat = pat[apply(pat,1,\(.x) all(!is.na(.x))),,drop = FALSE]
  if (nrow(pat) <= 0) return(NA)
  px = pat[,target[1],drop = TRUE]
  py = pat[,interact[1],drop = TRUE]
  ps = unique(c(px,py))
  ps = sort(unique(c(ps,sapply(ps,get_opposite_pat,USE.NAMES = FALSE))))
  pt = matrix(NA,
              nrow = length(ps),
              ncol = length(ps),
              dimnames = list(ps,ps))
  for (i in seq_along(px)) {
    if (is.na(pt[px[i],py[i]])) {
      pt[px[i],py[i]] = 1
    } else {
      pt[px[i],py[i]] = pt[px[i],py[i]] + 1
    }
  }
  return(pt)
}

detect_nature_global = \(pat,target,interact){
  pat = pat[apply(pat,1,\(.x) all(!is.na(.x))),,drop = FALSE]
  if (nrow(pat) <= 0) return(rep(NA,5))
  # Per-character ratio
  v = unname(apply(pat[,c(target[1],interact[1]),drop = FALSE],2,\(.x) paste0(.x,collapse = "")))
  tot_p = count_match_pat(v[1],v[2])
  # Overall character ratio 
  m = gen_pat_matrix(pat,target,interact)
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
  total = ifelse(!is.na(mean(m,na.rm = TRUE)),mean(m,na.rm = TRUE),1)
  return(c("pos" = pos / total, 
           "neg" = neg / total, 
           "dark" = dark / total, 
           tot_p))
}

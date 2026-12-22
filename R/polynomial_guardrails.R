# Complete-case decisions are kept with original row positions and labels.
.rf_poly_row_audit <- function(data,response,factors,block=NULL) {
  cols <- c(response,factors,block)
  if(!all(cols %in% names(data))) .rf_stop("Missing columns required for row audit.")
  why <- rep("",nrow(data))
  for(v in cols) {
    x <- data[[v]]
    if(!is.atomic(x) || !is.null(dim(x))) .rf_stop("Columns must be atomic vectors: ",v)
    bad <- is.na(x) | (if(is.numeric(x)) !is.finite(x) else FALSE)
    why[bad] <- ifelse(nzchar(why[bad]),paste(why[bad],v,sep="; "),v)
  }
  data.frame(row_index=seq_len(nrow(data)),row_id=rownames(data),included=!nzchar(why),reason=why,stringsAsFactors=FALSE)
}

# Deliberately distinguish exact constant responses and numerical exact fits.
.rf_poly_fit_status <- function(m) {
  y <- as.numeric(stats::model.response(stats::model.frame(m)))
  e <- as.numeric(stats::residuals(m))
  if(!length(y) || any(!is.finite(c(y,e)))) .rf_stop("Nonfinite fitted response or residual.")
  if(all(y==y[1L])) return("constant_response")
  if(max(abs(e))<=100*.Machine$double.eps*max(max(abs(y)),.Machine$double.xmin)) return("numerically_exact")
  "regular"
}

# Strong hierarchy for all parents, weak for interactions only.
.rf_hierarchy_allowed <- function(active,parents,hierarchy) {
  vapply(active,function(candidate) {
    left <- setdiff(active,candidate)
    all(vapply(left,function(t) {
      pr <- parents[[t]]
      if(!length(pr)) return(TRUE)
      if(hierarchy=="strong" || length(pr)==1L) all(pr %in% left) else any(pr %in% left)
    },logical(1)))
  },logical(1))
}

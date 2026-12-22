.rf_design_factor_names <- function(factors) {
  if(!is.character(factors)||!length(factors)%in%2:4||anyNA(factors)||any(!nzchar(factors))||anyDuplicated(factors)||any(factors%in%c('subset','standard_order','run_order'))) .rf_stop('Use two to four distinct factor names, excluding metadata names.')
}
.rf_design_count <- function(x,label,minimum=0L) {
  if(!is.numeric(x)||length(x)!=1L||!is.finite(x)||x<minimum||x!=floor(x)||x>10000) .rf_stop(label,' must be an integer in range.')
}
.rf_subset_matrix <- function(k,r,a=1,half=FALSE) {
  if(r==0L) return(matrix(0,1,k))
  signs <- as.matrix(expand.grid(rep(list(c(-1,1)),r),KEEP.OUT.ATTRS=FALSE))
  if(half) signs <- signs[apply(signs,1,prod)==1,,drop=FALSE]
  do.call(rbind,lapply(utils::combn(k,r,simplify=FALSE),function(j) {z <- matrix(0,nrow(signs),k); z[,j] <- a*signs; z}))
}
.rf_design_finish <- function(X,labels,factors,randomize,seed,type) {
  if(!is.logical(randomize)||length(randomize)!=1L||is.na(randomize)) .rf_stop('randomize must be logical.')
  d <- as.data.frame(X); names(d) <- factors; d$subset <- labels; d$standard_order <- seq_len(nrow(d))
  if(randomize) {restore <- .rf_boot_restore(seed); on.exit(restore(),add=TRUE); d <- d[sample.int(nrow(d)),,drop=FALSE]}
  rownames(d) <- NULL; d$run_order <- seq_len(nrow(d)); attr(d,'rsmFlow_design_type') <- type; attr(d,'rsmFlow_factors') <- factors; class(d) <- c('rsmFlow_design',class(d)); d
}
#' Classical unblocked response surface designs in coded coordinates
#' @param factors Two to four quantitative factor names.
#' @param type Circumscribed, face-centered, inscribed CCD or Box-Behnken.
#' @param n0 Number of center replicates.
#' @param alpha Rotatable full factorial axial distance, or explicit numeric distance >=1 for CCD.
#' @param randomize Randomize run order.
#' @param seed Seed when randomizing; caller RNG restored.
#' @return Data frame of coded settings and run metadata. No block allocation is implied.
#' @export
rsm_classical_design <- function(factors,type=c('ccc','ccf','cci','bbd'),n0=5L,alpha='rotatable',randomize=FALSE,seed=123L) {
  .rf_design_factor_names(factors); type <- match.arg(type); .rf_design_count(n0,'n0'); k <- length(factors)
  if(type=='bbd') {
    if(k<3L) .rf_stop('Box-Behnken requires at least three factors.')
    X <- .rf_subset_matrix(k,2L); labels <- rep('S2',nrow(X))
  } else {
    a <- if(identical(alpha,'rotatable')) (2^k)^(1/4) else alpha
    if(type=='ccf') a <- 1
    if(!is.numeric(a)||length(a)!=1L||!is.finite(a)||a<1) .rf_stop('alpha must be rotatable or numeric >=1.')
    X <- rbind(.rf_subset_matrix(k,k),.rf_subset_matrix(k,1L,a)); labels <- c(rep('factorial',2^k),rep('axial',2*k))
    if(type=='cci') X <- X/a
  }
  if(n0>0) {X <- rbind(X,matrix(0,n0,k)); labels <- c(labels,rep('center',n0))}
  .rf_design_finish(X,labels,factors,randomize,seed,type)
}

#' Full and fractional subset response surface designs
#' @param factors Two to four quantitative factor names.
#' @param subsets Named integer counts of full S0,...,Sk and half H3/H4 subsets; half subsets use positive sign product.
#' @param region Cube (unit nonzero coordinates) or sphere (nonzero coordinates radius/sqrt(r)).
#' @param radius Positive sphere radius; default sqrt(number of factors).
#' @param randomize,seed Run order controls.
#' @return Coded design with subset and run metadata. Rank and replication must be audited separately.
#' @export
rsm_subset_design <- function(factors,subsets,region=c('cube','sphere'),radius=sqrt(length(factors)),randomize=FALSE,seed=123L) {
  .rf_design_factor_names(factors); region <- match.arg(region); k <- length(factors)
  valid <- c(paste0('S',0:k),if(k>=3L) paste0('H',3:k))
  if(!is.numeric(subsets)||!length(subsets)||is.null(names(subsets))||anyNA(names(subsets))||anyDuplicated(names(subsets))||!all(names(subsets)%in%valid)) .rf_stop('Invalid named subset counts.')
  for(v in subsets) .rf_design_count(v,'subset count')
  if(!any(subsets>0)||!is.numeric(radius)||length(radius)!=1L||!is.finite(radius)||radius<=0) .rf_stop('Require positive counts and radius.')
  parts <- list(); labels <- character()
  for(nm in names(subsets)[subsets>0]) {
    r <- as.integer(substring(nm,2)); half <- startsWith(nm,'H'); a <- if(region=='sphere'&&r>0) radius/sqrt(r) else 1
    z <- .rf_subset_matrix(k,r,a,half); z <- z[rep(seq_len(nrow(z)),subsets[[nm]]),,drop=FALSE]
    parts[[nm]] <- z; labels <- c(labels,rep(nm,nrow(z)))
  }
  .rf_design_finish(do.call(rbind,parts),labels,factors,randomize,seed,paste0('subset_',region))
}
#' Seven theoretical four-factor subset recipes from Aftab et al. (2026)
#' @param factors Four quantitative factor names.
#' @param randomize,seed Run order controls (each recipe uses the supplied seed).
#' @return Named list of seven 32-run designs. These are theoretical Table 1/2 recipes, not appendix data.
#' @references Aftab, Ahmad and Nawaz (2026), doi:10.1002/qre.70325.
#' @export
rsm_aftab_designs <- function(factors=paste0('x',1:4),randomize=FALSE,seed=123L) {
  if(length(factors)!=4L) .rf_stop('Aftab recipes require four factors.')
  specs <- list(cube_S4_H4_S1=c(S4=1,H4=1,S1=1),cube_S4_2S1=c(S4=1,S1=2),cube_H4_S2=c(H4=1,S2=1),sphere_H4_H3_8S0=c(H4=1,H3=1,S0=8),sphere_S4_S1_8S0=c(S4=1,S1=1,S0=8),sphere_H3_S1_8S0=c(H3=1,S1=1,S0=8),sphere_S2_8S0=c(S2=1,S0=8))
  setNames(lapply(names(specs),function(nm) rsm_subset_design(factors,specs[[nm]],if(startsWith(nm,'cube')) 'cube' else 'sphere',randomize=randomize,seed=seed)),names(specs))
}

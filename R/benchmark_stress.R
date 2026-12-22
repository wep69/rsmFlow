.rf_stress_geometries <- c(sparse='boundary',coupled='interior',quartic='external',oscillatory='interior')

#' Stress-test scenario plan for sparse, coupled and nonquadratic truth
#' @param repetitions Independent datasets per scenario, 1 to 10000.
#' @param seed Master seed; caller RNG is restored.
#' @return 80 scenarios crossed with repetitions, compatible with rsm_benchmark_run.
#' @export
rsm_benchmark_stress_plan <- function(repetitions=2L,seed=20261211L) {
  .rf_design_count(repetitions,'repetitions',1L)
  restore <- .rf_boot_restore(seed); on.exit(restore(),add=TRUE)
  designs <- data.frame(k=c(2L,2L,3L,3L,3L),design=c('ccf','cci','ccf','cci','bbd'),stringsAsFactors=FALSE)
  s <- merge(designs,expand.grid(truth_type=names(.rf_stress_geometries),sigma=c(.1,.3),heteroscedastic=c(FALSE,TRUE),KEEP.OUT.ATTRS=FALSE,stringsAsFactors=FALSE),by=NULL,sort=FALSE)
  s$geometry <- unname(.rf_stress_geometries[s$truth_type]); s$scenario <- 80L+seq_len(nrow(s))
  p <- s[rep(seq_len(nrow(s)),each=repetitions),,drop=FALSE]
  p$replicate <- rep(seq_len(repetitions),times=nrow(s)); p$task <- sprintf('S%03d_R%05d',p$scenario,p$replicate)
  p$seed <- sample.int(.Machine$integer.max,nrow(p),replace=FALSE); rownames(p) <- NULL; p
}

.rf_benchmark_task_truth <- function(task) {
  if(!'truth_type'%in%names(task)) return(.rf_benchmark_truth(task$k,task$geometry))
  k <- task$k; type <- task$truth_type; a <- seq(.8,1.4,length.out=k); center <- seq(.25,-.25,length.out=k)
  if(type=='sparse') center[1L] <- 1
  if(type=='quartic') center[1L] <- 1.4
  mu <- function(X) {
    X <- as.matrix(X); d <- sweep(X,2L,center,'-'); q <- sweep(d^2,2L,a,'*')
    loss <- switch(type,
      sparse=.7*(1-X[,1L])+rowSums(q[,-1L,drop=FALSE]),
      coupled=rowSums(q)+.5*(d[,1L]+d[,2L])^2,
      quartic=rowSums(q)+.35*rowSums(d^4)+.2*d[,1L]^2*d[,2L]^2,
      oscillatory=rowSums(q)+.3*rowSums(1-cos(pi*d)))
    10-loss
  }
  z <- pmin(1,pmax(-1,center))
  list(mu=mu,maximum=z,value=mu(matrix(z,nrow=1)),center=center)
}

#' Paired comparisons of benchmark methods on common successful tasks
#' @param results Task-method results from one benchmark plan and runner.
#' @param reference Name of the reference method.
#' @return Scenario-method-metric contrasts, common-success counts, missing pairs,
#' failure counts, paired MCSE and win/tie/loss counts for error metrics.
#' @export
rsm_benchmark_paired <- function(results,reference='fixed') {
  metrics <- c('grid_rmse','grid_mae','grid_bias','optimum_distance','regret','true_response_at_optimum')
  # Reuse schema validation, including uniqueness of task/method keys.
  invisible(rsm_benchmark_summary(results))
  if(!is.character(reference)||length(reference)!=1L||is.na(reference)||!reference%in%results$method) .rf_stop('Unknown reference method.')
  metadata <- intersect(c('scenario','seed','replicate','k','design','geometry','truth_type','sigma','heteroscedastic','n_train'),names(results))
  # Generation failure can have missing n_train; compare known metadata only.
  for(nm in metadata) if(any(vapply(split(results[[nm]],results$task),function(z) length(unique(z[!is.na(z)]))>1L,logical(1)))) .rf_stop('Inconsistent task metadata: ',nm,'.')
  methods <- setdiff(unique(results$method),reference)
  if(!length(methods)) .rf_stop('At least one comparator is required.')
  rows <- list()
  for(sc in unique(results$scenario)) {
    d <- results[results$scenario==sc,,drop=FALSE]; tasks <- unique(d$task)
    a <- d[d$method==reference,,drop=FALSE]; ia <- match(tasks,a$task)
    for(method in methods) {
      b <- d[d$method==method,,drop=FALSE]; ib <- match(tasks,b$task)
      present <- !is.na(ia)&!is.na(ib); paired <- which(present)
      ok <- paired[a$status[ia[paired]]=='ok'&b$status[ib[paired]]=='ok']
      for(nm in metrics) {
        valid <- ok[is.finite(a[[nm]][ia[ok]])&is.finite(b[[nm]][ib[ok]])]
        delta <- b[[nm]][ib[valid]]-a[[nm]][ia[valid]]; n <- length(delta)
        # Lower is better only for nonnegative errors; bias is signed, not ranked.
        direction <- if(nm=='grid_bias') NA_real_ else if(nm=='true_response_at_optimum') -1 else 1
        tol <- 1e-10*pmax(1,abs(a[[nm]][ia[valid]]),abs(b[[nm]][ib[valid]]))
        dd <- delta*direction
        rows[[length(rows)+1L]] <- data.frame(scenario=sc,reference=reference,method=method,metric=nm,
          requested=length(tasks),missing_pairs=sum(!present),common_success=length(ok),valid=n,
          reference_failed=sum(a$status=='failed'),method_failed=sum(b$status=='failed'),
          mean_difference=if(n) mean(delta) else NA_real_,mcse=if(n>1L) stats::sd(delta)/sqrt(n) else NA_real_,
          wins=if(is.na(direction)) NA_integer_ else sum(dd< -tol),ties=if(is.na(direction)) NA_integer_ else sum(abs(dd)<=tol),losses=if(is.na(direction)) NA_integer_ else sum(dd>tol),stringsAsFactors=FALSE)
      }
    }
  }
  out <- do.call(rbind,rows); rownames(out) <- NULL; out
}

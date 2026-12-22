#' Canonical analysis of a fitted second-order response surface
#'
#' The quadratic form is recovered directly from polynomial coefficients.
#' Numerical classification uses the standardized rectangular region.
# internal core
# Recover coefficients algebraically, without response-scale finite differences.
.rf_quadratic <- function(object) {
  if (!inherits(object,"rsmFlow_fit")) .rf_stop("A Gaussian polynomial fit is required.")
  m <- object$model; cf <- stats::coef(m); X <- stats::model.matrix(m)
  if (any(!is.finite(cf)) || m$rank < ncol(X)) .rf_stop("Polynomial is not fully estimable.")
  f <- object$factors; k <- length(f)
  terms <- .rf_poly_terms(object); assign <- attr(X,"assign")
  b <- setNames(numeric(k),f); B <- matrix(0,k,k,dimnames=list(f,f))
  for(j in seq_along(terms)) {
    z <- terms[[j]]; if(z$kind=="block") next
    v <- cf[assign==j]; if(length(v)!=1L) .rf_stop("Unexpected polynomial term structure.")
    i <- z$index[1]
    if(z$kind=="linear") b[i] <- v
    if(z$kind=="quadratic") B[i,i] <- v
    if(z$kind=="interaction") B[i,z$index[2]] <- B[z$index[2],i] <- v/2
  }
  list(b=b,B=B)
}

.rf_canonical_lm <- function(object, tol = 1e-7) {
  if (object$order != 2L) .rf_stop("Canonical analysis requires a second-order model.")
  if(length(tol)!=1L || !is.finite(tol) || tol<=0 || tol>=1) .rf_stop("tol must lie between zero and one.")
  q <- .rf_quadratic(object); B <- q$B; k <- length(q$b)
  center <- object$bounds$lower/2+object$bounds$upper/2
  half <- object$bounds$upper/2-object$bounds$lower/2
  g <- as.vector(q$b+2*B%*%center)
  Bc <- B*outer(half,half); gc <- g*half
  if(any(!is.finite(c(Bc,gc))) || any(half<=0)) .rf_stop("Canonical geometry is not finite; fit in coded units.")
  ec <- eigen(Bc,symmetric=TRUE); ev <- eigen(B,symmetric=TRUE)
  rownames(ec$vectors) <- rownames(ev$vectors) <- object$factors
  # A constant fitted response has no unique stationary point even if QR
  # coefficients contain floating-point noise. Use a scale-aware floor.
  pred_scale <- max(abs(stats::fitted(object$model)),.Machine$double.xmin)
  flat_tol <- max(tol*max(abs(ec$values)),100*.Machine$double.eps*pred_scale)
  singular <- any(abs(ec$values)<=flat_tol)
  xs <- if(singular) rep(NA_real_,k) else center-half*as.vector(solve(Bc,gc))/2
  names(xs) <- object$factors
  pred <- if(all(is.finite(xs))) .rf_predict_scalar(object,xs) else NA_real_
  nature <- if(all(ec$values < -flat_tol)) "maximum" else if(all(ec$values > flat_tol)) "minimum" else if(any(ec$values > flat_tol) && any(ec$values < -flat_tol)) "saddle" else "ridge/flat"
  inside <- all(is.finite(xs)) && all(xs>=object$bounds$lower & xs<=object$bounds$upper)
  structure(list(stationary_point=xs,predicted_response=pred,B=B,gradient_at_center=setNames(g,object$factors),
    center=center,eigenvalues=ev$values,eigenvectors=ev$vectors,coded_B=Bc,coded_eigenvalues=ec$values,
    coded_eigenvectors=ec$vectors,nature=nature,singular_or_flat=singular,inside_region=inside,
    warning=if(singular) "Curvature is singular or near-flat on the standardized region; no unique stationary point is reported." else if(!inside) "Stationary point lies outside the declared experimental bounds." else if(nature=="saddle") "The stationary point is a saddle, not an optimum." else NULL),class="rsmFlow_canonical")
}

#' Steepest ascent or descent path for a first-order local approximation
#' @export
rsm_steepest <- function(object, direction = c("ascent", "descent"), step = 0.1,
                         n_steps = 10, start = NULL, standardized = TRUE) {
  direction <- match.arg(direction)
  if (!inherits(object, "rsmFlow_fit")) .rf_stop("object must be an rsmFlow_fit.")
  k <- length(object$factors)
  if (is.null(start)) start <- (object$bounds$lower + object$bounds$upper)/2
  eps <- pmax((object$bounds$upper - object$bounds$lower) * 1e-5, 1e-7)
  grad <- numeric(k)
  for (j in seq_len(k)) {
    xp <- xm <- start; xp[j] <- xp[j] + eps[j]; xm[j] <- xm[j] - eps[j]
    grad[j] <- (.rf_predict_scalar(object, xp) - .rf_predict_scalar(object, xm))/(2*eps[j])
  }
  if (direction == "descent") grad <- -grad
  half <- (object$bounds$upper - object$bounds$lower)/2
  grad_work <- if (standardized) grad * half else grad
  if (sqrt(sum(grad_work^2)) < .Machine$double.eps) .rf_stop("Gradient is approximately zero at the starting point.")
  d <- grad_work/sqrt(sum(grad_work^2))
  scale_vec <- if (standardized) half else rep(1, k)
  pts <- t(vapply(0:n_steps, function(s) start + s * step * d * scale_vec, numeric(k)))
  for (j in seq_len(k)) pts[,j] <- pmin(pmax(pts[,j], object$bounds$lower[j]), object$bounds$upper[j])
  out <- as.data.frame(pts); names(out) <- object$factors
  out$step <- 0:n_steps
  out$predicted <- apply(pts, 1, function(z) .rf_predict_scalar(object, z))
  out
}

#' Ridge analysis within the bounded experimental region
#' @export
rsm_ridge <- function(object, radii = seq(0.1, 1, by = 0.1), goal = c("max", "min"),
                      center = NULL, n_starts = 20, seed = 123) {
  goal <- match.arg(goal)
  if (!inherits(object, "rsmFlow_fit")) .rf_stop("object must be an rsmFlow_fit.")
  set.seed(seed)
  k <- length(object$factors)
  if (is.null(center)) center <- (object$bounds$lower + object$bounds$upper)/2
  half <- (object$bounds$upper - object$bounds$lower)/2
  if (any(!is.finite(radii)) || any(radii < 0) || any(center < object$bounds$lower | center > object$bounds$upper)) .rf_stop("Invalid ridge radii or center.")
  rows <- lapply(radii, function(r) {
    best <- NULL
    for (s in seq_len(n_starts)) {
      u <- stats::rnorm(k); u <- u/sqrt(sum(u^2))
      z0 <- center + half * r * u
      fn <- function(theta) {
        u <- theta/sqrt(sum(theta^2) + 1e-15)
        x <- center + half * r * u
        if (any(x < object$bounds$lower | x > object$bounds$upper)) return(1e100)
        val <- .rf_predict_scalar(object, x)
        if (goal == "max") -val else val
      }
      op <- stats::optim(u, fn, method = "BFGS")
      u2 <- op$par/sqrt(sum(op$par^2) + 1e-15)
      x <- center + half * r * u2
      if (any(x < object$bounds$lower | x > object$bounds$upper)) next
      val <- .rf_predict_scalar(object, x)
      if (is.null(best) || (goal == "max" && val > best$val) || (goal == "min" && val < best$val)) best <- list(x = x, val = val)
    }
    if (is.null(best)) return(c(radius=r, setNames(rep(NA_real_, k), object$factors), predicted=NA_real_))
    c(radius = r, setNames(best$x, object$factors), predicted = best$val)
  })
  as.data.frame(do.call(rbind, rows), check.names = FALSE)
}

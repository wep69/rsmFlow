# Execute after installing the source package into an isolated library.
# Rscript scripts/benchmarks/validate_04d05c.R
library(rsmFlow)
d <- expand.grid(N=c(0,50,100),P=c(0,25,50),rep=1:2)
d$yield <- 20-((d$N-60)/50)^2-((d$P-35)/25)^2
d$quality <- 10-((d$N-25)/50)^2-((d$P-20)/25)^2
m <- rsm_fit_many(d,c("yield","quality"),c("N","P"),select=FALSE,coding="auto")
a <- rsm_geometry_audit(m$fits$yield)
stopifnot(a$passed)
g <- c(yield="max",quality="max")
L <- list(yield=list(low=10,high=20),quality=list(low=4,high=10))
z <- rsm_multi_compare(m,g,L,grid_n=17,region="hull",linear=list(A=matrix(c(1,1),1,dimnames=list(NULL,c("N","P"))),b=110))
stopifnot(nrow(z$solutions)==4L,length(z$pareto)>0L,all(z$candidates$feasible[z$solutions$candidate]),all(rowSums(z$original[z$pareto,,drop=FALSE])<=110))
print(a$checks); print(z$solutions); print(sessionInfo())

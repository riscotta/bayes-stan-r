# Minimal implementation checks; not the E06 null-calibration.
source("scripts/pi-bayesian/e07_executor.R")
stopifnot(getRversion()=="4.5.1")
set.seed(6150001L)
fail <- function(expr) inherits(try(force(expr),silent=TRUE),"try-error")
# Hand-calculated transition table; exact posterior mean and evidence identities.
x <- c(0L,1L,0L,1L,0L,1L,2L,2L,0L,9L)
z <- safe_counts(x,2L,6L)
stopifnot(z[1,2]==3L,z[2,1]==2L,sum(z)==5L,
  safe_counts(x,7L,7L)[2,3]==1L, safe_counts(x,9L,9L)[3,1]==1L)
stopifnot(all(abs(predict_one(x[1:6],4L,1)[1:10]-c(3,rep(1,9))/12)<1e-12))
for(k in 1:4) for(a in aa) for(t in 4:10) {
  alt <- x; alt[t:10] <- (alt[t:10]+3L)%%10L
  for(end in c(3L,t-1L)) {
    p <- predict_one(x[1:(t-1L)],k,a,end)
    stopifnot(identical(p,predict_one(alt[1:(t-1L)],k,a,end)),abs(sum(p)-1)<1e-12,all(p>0))
  }
}
# Compare both target types and both protocols with a direct score-before-update calculation.
x <- sample.int(10L,120L,replace=TRUE)-1L
tr <- safe_counts(x,2L,60L); te <- safe_counts(x,61L,120L)
for(a in aa) {
  expected <- scores(tr,te,a)
  direct <- matrix(0,4L,4L)
  for(k in 1:4) for(t in 61:120) {
    p <- predict_one(x[1:(t-1L)],k,a,60L)
    q <- predict_one(x[1:(t-1L)],k,a)
    j <- x[t]+1L; b <- which((0:9)%%2L==x[t]%%2L)
    direct[,k] <- direct[,k]+log2(c(p[j],sum(p[b]),q[j],sum(q[b])))/60
  }
  stopifnot(max(abs(expected-direct))<1e-10,
    max(abs(block_scores(x,61L,120L,tr,a)$mean-direct))<1e-10,
    max(abs((ev(tr+te,a)-ev(tr,a))/log(2)-60*direct[3,]))<1e-8)
}
# No data-dependent choices; smaller test intervals may appear only in fixed,
# mechanical fits at larger scales, never in a selection/calibration path.
protected <- lapply(scales,function(n)c(as.integer(n*.8)+1L,n))
stopifnot(all(vapply(1:3,function(i)max(protected[[i]])<=.6*scales[i+1L] &&
  max(protected[[i]])<min(protected[[i+1L]]),TRUE)))
o <- tempfile(fileext=".rds")
stopifnot(fail(atomic_result(scales,function(n,s) {
  if(s==3L) stop("injected");list(N=n)
},o,function() list(check=TRUE))),!file.exists(o))
atomic_result(scales,function(n,s)list(N=n),o,function()list(check=TRUE))
stopifnot(identical(vapply(readRDS(o)$results,function(z)z$N,0L),scales))
unlink(o)
stopifnot(evidence_grade(rep(log(10),4))=="INCONCLUSIVE",
  evidence_grade(rep(log(10)+2e-6,4))=="FAVOR_NUMERATOR",
  evidence_grade(rep(-log(10)-2e-6,4))=="FAVOR_DENOMINATOR")
e <- matrix(0,4,4); e[2,] <- log(10)+1
cov <- array(TRUE,c(4,2,4)); flags <- array(FALSE,c(4,4,8))
p <- list(mean=matrix(c(0,0,0,0,1,1,1,1,rep(0,8)),4),block=array(0,c(10,4,4)),targets=rep(1,10))
pred <- rep(list(p),4)
stopifnot(pair_results(e,cov,flags,pred)[[1]]$joint)
flags[1,1,1] <- TRUE
stopifnot(!pair_results(e,cov,flags,pred)[[1]]$joint)
cat("E07_SCORE_POSTERIOR_INDEX_ATOMIC_GATES=PASS\n")
# Exact path equivalence to the former scalar inverse CDF with fixed RNG.
scalar_path <- function(th,first,n) {
  G <- nrow(th); y <- integer(n+1L); y[1] <- first
  cum <- t(apply(th,1,cumsum)); cum[,10] <- 1; u <- runif(n)
  for(t in 2:(n+1L)) {
    g <- if(G==1L) 1L else if(G==2L) y[t-1L]%%2L+1L else y[t-1L]+1L
    y[t] <- sum(u[t-1L]>cum[g,])
  }
  y
}
for(G in c(1L,2L,10L)) for(a in aa) {
  set.seed(6150003L)
  th <- draw(matrix(1L,G,10L),a)
  set.seed(6150004L); ref <- scalar_path(th,0L,2000L); rng <- .Random.seed
  set.seed(6150004L); got <- path(th,0L,2000L)
  stopifnot(identical(ref,got),identical(rng,.Random.seed))
}
v <- c(0,.1,.1,.2,1)
u <- c(0,.05,.1,.15,.2,1)
stopifnot(identical(findInterval(u,v,left.open=TRUE),
  vapply(u,function(x) sum(x>v),integer(1))))
cat("E07_PATH_EXACT_RNG_EQUIVALENCE=PASS\n")
# One representative full-scale synthetic run, not four cohorts of calibration.
# Exact production routines: full 10^7 size, all models/priors, 3 posterior
# splits, 399 PPC replicates, both predictive protocols, 10 subblocks.
set.seed(6150002L)
x <- sample.int(10L,max(scales),replace=TRUE)-1L
start <- clock()
r <- scale_compute(x,max(scales),4L,start,120)
elapsed <- clock()-start
stopifnot(r$N==max(scales),length(r$comparisons)==6L,all(is.finite(r$ppc_p)),
  identical(dim(r$ppc_p),c(4L,4L,8L)),
  nrow(r$posterior[[4]][[4]][[3]]$derived)==221L,
  nrow(r$posterior[[3]][[4]][[3]]$derived)==12L,
  all(r$posterior[[4]][[4]][[3]]$derived$mcse<=.005),
  all(vapply(r$test,function(z) sum(z$targets)==2000000L,TRUE)))
# Conservatively budget four times the largest scale's measured work plus
# 30 s for the already benchmarked generation/integrity; no empirical work here.
est <- 4*elapsed+30
cat("E07_FULL_SCALE_SYNTHETIC=PASS\n")
cat("E07_FULL_SCALE_SECONDS=",elapsed,"\n",sep="")
cat("E07_CONSERVATIVE_TOTAL_SECONDS=",est,"\n",sep="")
cat("E07_ESTIMATED_UNDER_120=",est<=120,"\n",sep="")
cat("E07_R_VERSION=",as.character(getRversion()),"\n",sep="")
cat("E07_SYNTHETIC_ONLY_COMPLETE\n")

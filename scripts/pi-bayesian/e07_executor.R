# E07: frozen conjugate executor. The functions below reproduce E06 kernels.
cts <- function(x,lo,hi) {
  stopifnot(length(lo)==1L,length(hi)==1L,is.finite(lo),is.finite(hi),lo==as.integer(lo),hi==as.integer(hi),lo>=2L, hi<=length(x), lo<=hi)
  j <- seq.int(lo,hi)
  stopifnot(all(x[j-1L] %in% 0:9),all(x[j] %in% 0:9))
  matrix(tabulate(10L*x[j-1L]+x[j]+1L,100L),10L,10L,byrow=TRUE)
}
rows <- function(z) list(matrix(colSums(z),1L),rbind(colSums(z[seq(1,9,2),,drop=FALSE]),colSums(z[seq(2,10,2),,drop=FALSE])),z)
loge <- function(z,a) sum(lgamma(10*a)-lgamma(rowSums(z)+10*a)+rowSums(lgamma(z+a)-lgamma(a)))
ev <- function(z,a) c(-sum(z)*log(10),vapply(rows(z),loge,numeric(1),a=a))
bin <- function(z) cbind(rowSums(z[,seq(1,9,2),drop=FALSE]),rowSums(z[,seq(2,10,2),drop=FALSE]))
lebin <- function(z,a) sum(lbeta(z[,1]+5*a,z[,2]+5*a)-lbeta(5*a,5*a))
pm <- function(z,a) (z+a)/(rowSums(z)+10*a)
scores <- function(tr,te,a) {
  rr <- rows(tr); tt <- rows(te); den <- sum(te)
  f <- vapply(1:3,function(i) sum(tt[[i]]*log2(pm(rr[[i]],a)))/den,0.)
  b <- vapply(1:3,function(i) sum(bin(tt[[i]])*log2(bin(pm(rr[[i]],a))))/den,0.)
  oi <- (ev(tr+te,a)-ev(tr,a))/den/log(2)
  op <- c(-1,vapply(1:3,function(i) (lebin(bin(rr[[i]]+tt[[i]]),a)-lebin(bin(rr[[i]]),a))/den/log(2),0.))
  rbind(c(-log2(10),f),c(-1,b),oi,op)
}

discrepancy <- function(y) {
  d <- y[-1L]; n <- length(d); par <- d%%2L
  z <- cts(y,2L,length(y)); freq <- tabulate(d+1L,10L)/n
  blk <- matrix(d,nrow=100L)
  bfreq <- apply(blk,2,function(w) tabulate(w+1L,10L)/length(w))
  pooled <- rows(z)[[2L]]; within <- 0
  for(i in 1:10) if(sum(z[i,])>0) {
    g <- (i-1L)%%2L+1L
    within <- max(within,abs(z[i,]/sum(z[i,])-pooled[g,]/sum(pooled[g,])))
  }
  c(max(abs(freq-.1)),max(abs(z/n-.01)),
    mean(par==y[-length(y)]%%2L),
    abs(mean(par[seq(1,n,2)])-mean(par[seq(2,n,2)])),
    mean(par[3:n]==par[1:(n-2)]),max(rle(par)$lengths),
    max(abs(bfreq-freq)),within)
}
draw <- function(z,a) {
  q <- matrix(rgamma(length(z),shape=as.vector(z+a)),nrow(z))
  q/rowSums(q)
}
path <- function(th,first,n) {
  G <- nrow(th); y <- integer(n+1L); y[1] <- first
  stopifnot(all(is.finite(th)), all(th>=0), all(abs(rowSums(th)-1)<1e-12))
  cum <- t(apply(th,1,cumsum)); cum[,10] <- 1; u <- runif(n)
  # Inverse CDF for every candidate context, computed once per trajectory.
  # left.open matches the original strict comparison u > cum, including ties.
  next_by_context <- matrix(vapply(seq_len(G),
    function(g) findInterval(u,cum[g,],left.open=TRUE),integer(n)),
    nrow=n,ncol=G)
  if(G==1L) return(c(first,next_by_context[,1L]))
  for(t in seq_len(n)) {
    g <- if(G==2L) y[t]%%2L+1L else y[t]+1L
    y[t+1L] <- next_by_context[t,g]
  }
  y
}

tab_for <- function(z,k) if(k==1L) matrix(numeric(),0,10) else rows(z)[[k-1L]]
ppc <- function(window,z,k,a) {
  stopifnot(length(window)==2001L)
  observed <- discrepancy(window)
  reps <- replicate(399L, {
    th <- if(k==1L) matrix(.1,1L,10L) else draw(z,a)
    discrepancy(path(th,window[1L],2000L))
  })
  p <- pmin(1,2*pmin(1+rowSums(reps>=observed),1+rowSums(reps<=observed))/400)
  stopifnot(all(is.finite(p)),all(p>=.005 & p<=1))
  list(p=p,observed=observed,contexts=rowSums(cts(window,2L,2001L)))
}

aa <- c(.5,1,10,50)
scales <- as.integer(10^(4:7))
models <- c("M00","M01","M02-P","M02")
pairs <- t(combn(1:4,2))
RNGkind("Mersenne-Twister","Inversion","Rejection")
clock <- function() proc.time()[["elapsed"]]
budget <- function(start, cap) if(clock()-start>cap) stop("E07 computation cap exceeded",call.=FALSE)
safe_counts <- function(x,lo,hi) {
  z <- cts(x,lo,hi)
  stopifnot(sum(z)==hi-lo+1L)
  z
}
predict_one <- function(history,k,a,end=length(history)) {
  stopifnot(length(history)>=2L,end>=2L,end<=length(history))
  if(k==1L) return(rep(.1,10))
  th <- pm(tab_for(safe_counts(history,2L,end),k),a)
  g <- if(k==2L) 1L else if(k==3L) tail(history,1)%%2L+1L else tail(history,1)+1L
  as.numeric(th[g,])
}
# Conditional scores for ten contiguous blocks; online integrated via telescoping
# Dirichlet/Beta normalizers. Fixed scoring always uses the same fit counts.
block_scores <- function(x,lo,hi,fit,a) {
  stopifnot(hi-lo+1L>=10L)
  edge <- as.integer(floor(seq(0,hi-lo+1L,length.out=11L)))+lo
  cur <- fit
  out <- array(NA_real_,c(10L,4L,4L),
    dimnames=list(NULL,c("frozen_identity","frozen_parity","online_identity","online_parity"),models))
  sizes <- diff(edge)
  for(b in 1:10) {
    z <- safe_counts(x,edge[b],edge[b+1L]-1L)
    f <- scores(fit,z,a)
    o <- scores(cur,z,a)
    out[b,,] <- rbind(f[1:2,,drop=FALSE],o[3:4,,drop=FALSE])
    cur <- cur+z
  }
  agg <- apply(out,c(2,3),function(v) weighted.mean(v,sizes))
  ref <- scores(fit,cur-fit,a)
  stopifnot(max(abs(agg-ref))<1e-8,all(is.finite(out)))
  list(mean=agg,block=out,targets=sizes)
}
# Independent direct Dirichlet draws. No MCMC, no selected prior.
theta_draws <- function(z,a,B) {
  lapply(seq_len(nrow(z)),function(g) {
    q <- matrix(rgamma(B*10L,shape=rep(z[g,]+a,each=B)),B,10L)
    th <- q/rowSums(q)
    stopifnot(all(is.finite(th)),all(th>0),max(abs(rowSums(th)-1))<1e-12)
    th
  })
}
even <- seq(1,9,2)
derived <- function(th,w,k) {
  B <- nrow(th[[1L]])
  res <- list()
  if(k==3L) {
    d <- th[[1L]]-th[[2L]]
    colnames(d) <- paste0("delta_even_odd_digit_",0:9)
    res[[1L]] <- cbind(d,delta_even_odd_parity=rowSums(d[,even,drop=FALSE]))
  }
  if(k==4L) {
    for(i in 1:9) for(j in (i+1L):10L) if((i-j)%%2L==0L) {
      d <- th[[i]]-th[[j]]
      nm <- paste0("delta_",i-1L,"_",j-1L)
      colnames(d) <- paste0(nm,"_digit_",0:9)
      dp <- matrix(rowSums(d[,even,drop=FALSE]),ncol=1L,dimnames=list(NULL,paste0(nm,"_parity")))
      res[[length(res)+1L]] <- cbind(d,dp)
    }
    stopifnot(length(res)==20L)
  }
  mix <- Reduce(`+`,Map(function(x,p) x*p,th,w))
  mi <- Reduce(`+`,Map(function(x,p) p*rowSums(x*log2(x/mix)),th,w))
  stopifnot(all(mi>=-1e-12),all(mi<=log2(10)+1e-12))
  res[[length(res)+1L]] <- matrix(pmax(mi,0),B,1L,dimnames=list(NULL,"MI_bits"))
  do.call(cbind,res)
}
exact_marginals <- function(z,a,k) {
  n <- rowSums(z)
  ans <- lapply(seq_len(nrow(z)),function(g) {
    shape <- c(z[g,]+a,sum(z[g,even])+5*a)
    total <- n[g]+10*a
    baseline <- c(rep(.1,10),.5)
    data.frame(context=g-1L,estimand=c(paste0("digit_",0:9),"parity_even"),
      mean=shape/total,lower=qbeta(.025,shape,total-shape),upper=qbeta(.975,shape,total-shape),
      p_above_reference=pbeta(baseline,shape,total-shape,lower.tail=FALSE),
      contrast_mean=shape/total-baseline,contrast_lower=qbeta(.025,shape,total-shape)-baseline,
      contrast_upper=qbeta(.975,shape,total-shape)-baseline,
      n=n[g],data_weight=n[g]/total,covered=n[g]>10*a)
  })
  do.call(rbind,ans)
}
posterior <- function(z,a,k,s,split,i) {
  if(k==1L) return(list(fixed=rep(.1,10L),MI_bits=0))
  n <- rowSums(z); w <- n/sum(n)
  # M01: exact marginal and parity Beta; no need to simulate identically-zero MI.
  if(k==2L) return(list(exact=exact_marginals(z,a,k),MI_bits=0))
  seed <- 6122700L+1000L*s+100L*split+10L*k+i
  set.seed(seed); u <- derived(theta_draws(z,a,10000L),w,k)
  set.seed(seed+10000L); v <- derived(theta_draws(z,a,10000L),w,k)
  both <- rbind(u,v)
  q <- function(x) apply(x,2,quantile,probs=c(.025,.975),names=FALSE)
  qu <- q(u); qv <- q(v); qq <- q(both)
  prob <- colMeans(both>0); mcse <- sqrt(prob*(1-prob)/nrow(both))
  tol <- ifelse(colnames(both)=="MI_bits",.01*log2(10),.02)
  qdiff <- apply(abs(qu-qv),2,max)
  stopifnot(length(prob)==ncol(both),all(is.finite(qq)))
  list(exact=exact_marginals(z,a,k),weights=w,seeds=c(seed,seed+10000L),
    derived=data.frame(estimand=colnames(both),mean=colMeans(both),lower=qq[1,],upper=qq[2,],
      p_positive=prob,mcse=mcse,max_quantile_diff=qdiff,tolerance=tol,
      numerical_ok=mcse<=.005 & qdiff<=tol,row.names=NULL))
}
evidence_grade <- function(b) {
  if(all(is.finite(b)&b>=log(10)+1e-6)) "FAVOR_NUMERATOR"
  else if(all(is.finite(b)&b<=-log(10)-1e-6)) "FAVOR_DENOMINATOR"
  else "INCONCLUSIVE"
}
pair_results <- function(e,cov,flags,pred) {
  lapply(seq_len(nrow(pairs)),function(j) {
    den <- pairs[j,1L]; num <- pairs[j,2L]
    b <- e[num,]-e[den,]
    g <- lapply(pred,function(p) {
      list(mean=p$mean[,num]-p$mean[,den],block=p$block[,,num]-p$block[,,den],targets=p$targets)
    })
    gte <- lapply(g,function(p)p$mean)
    gain_id <- all(vapply(gte,function(p)all(p[c(1,3)]>0),TRUE))
    gain_par <- all(vapply(gte,function(p)all(p[c(2,4)]>0),TRUE))
    coverage <- all(cov[c(den,num),,])
    adequacy <- !any(flags[c(den,num),,])
    strong <- evidence_grade(b)
    list(numerator=models[num],denominator=models[den],logBF=b,evidence=strong,
      coverage=coverage,adequacy=adequacy,gain_identity_all=gain_id,
      gain_parity_descriptive_all=gain_par,
      joint=strong=="FAVOR_NUMERATOR" && coverage && adequacy && gain_id,test_gain=g)
  })
}
scale_compute <- function(x,n,s,start,cap) {
  stopifnot(n==scales[s],length(x)>=n)
  t60 <- as.integer(n*3/5); t80 <- as.integer(n*4/5)
  bounds <- c(1L,t60,t80,n)
  z1 <- safe_counts(x,2L,t60); z2 <- safe_counts(x,t60+1L,t80); z3 <- safe_counts(x,t80+1L,n)
  zz <- list(z1,z1+z2,z1+z2+z3)
  stopifnot(identical(as.integer(vapply(zz,sum,0.)),c(t60-1L,t80-1L,n-1L)))
  e <- matrix(NA_real_,4,4,dimnames=list(models,as.character(aa)))
  cov <- array(TRUE,c(4L,2L,4L))
  flags <- array(FALSE,c(4L,4L,8L))
  ps <- obs <- array(NA_real_,c(4L,4L,8L))
  ppc_context <- NULL
  posts <- vector("list",4); scores_val <- scores_test <- vector("list",4)
  for(k in 1:4) {
    posts[[k]] <- vector("list",4)
    for(i in 1:4) {
      a <- aa[i]
      for(split in 1:2) cov[k,split,i] <- all(rowSums(tab_for(zz[[split]],k))>10*a)
      posts[[k]][[i]] <- lapply(1:3,function(split)posterior(tab_for(zz[[split]],k),a,k,s,split,i))
      set.seed(6140000L+1000L*s+100L*k+i)
      p <- ppc(x[t60+(0:2000)],tab_for(z1,k),k,a)
      ps[k,i,] <- p$p; obs[k,i,] <- p$observed; ppc_context <- p$contexts
      flags[k,i,] <- ps[k,i,]<=.05/8
      budget(start,cap)
    }
  }
  for(i in 1:4) {
    a <- aa[i]; e[,i] <- ev(zz[[3]],a)
    scores_val[[i]] <- block_scores(x,t60+1L,t80,z1,a)
    scores_test[[i]] <- block_scores(x,t80+1L,n,z1+z2,a)
    budget(start,cap)
  }
  comps <- pair_results(e,cov,flags,scores_test)
  for(j in seq_along(comps)) {
    den <- pairs[j,1]; num <- pairs[j,2]
    comps[[j]]$validation_gain <- lapply(scores_val,function(p)list(mean=p$mean[,num]-p$mean[,den],block=p$block[,,num]-p$block[,,den],targets=p$targets))
  }
  list(N=n,bounds=bounds,log_evidence=e,coverage=cov,ppc_p=ps,flags=flags,
    ppc_observed=obs,ppc_context_counts=ppc_context,
    marginal_N=tabulate(x[seq_len(n)]+1L,10L),
    posterior=posts,validation=scores_val,test=scores_test,comparisons=comps)
}
# One closed path; final result only after every required scale has finished.
# No model selection, input feedback, or partial output. Only summaries retained.
atomic_result <- function(plan,work,output,metadata) {
  stopifnot(identical(plan,scales),!file.exists(output),dir.exists(dirname(output)))
  result <- lapply(seq_along(plan),function(s) work(plan[s],s))
  stopifnot(identical(vapply(result,function(r)r$N,0L),scales))
  tmp <- tempfile(pattern=".complete-",tmpdir=dirname(output))
  on.exit(unlink(tmp),add=TRUE)
  saveRDS(c(metadata(),list(results=result)),tmp)
  stopifnot(file.rename(tmp,output))
  invisible(TRUE)
}
closed <- function(x,output,cap=120) {
  stopifnot(is.integer(x),length(x)==max(scales),all(x>=0L & x<=9L),!file.exists(output))
  start <- clock()
  atomic_result(scales,function(n,s) scale_compute(x,n,s,start,cap),output,function() {
    budget(start,cap)
    list(protocol="c9ae4d1d94797cc57fb0ca06d591cc3283b043e7",R=R.version.string,
      priors=aa,models=models,elapsed=clock()-start)
  })
}

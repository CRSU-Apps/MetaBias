## metapen() conducting the penalization method by tuning lambda or by
## tuning tau (the between-study standard deviation).
## arguments: tuning.way represents the tuning parameter is used in the
## penalization method, it has two levels, "tau" and "lambda".
MetaPen <- function(y, s2, re.method = "ML", tuning.way = "tau", upp,
                    n.cand = 100, penalty = "tau2", lambda, n.lambda,
                    lambda.scale = "log", tau2.ml, lam.c = 1.2,
                    tol = 10^(-10)){
  if(length(y) != length(s2) | any(s2 < 0))
    stop("error in input data.")
  I <- length(y)
  if(tuning.way == "tau"){
    w <- 1/s2
    y.bar <- sum(w*y)/sum(w)
    Q <- sum(w*(y - y.bar)^2)
    if(Q < I - 1) Q <- I - 1
    I2 <- (Q - (I - 1))/Q
    if(re.method == "ML"){
      tau2.re <- metaml(y, s2, tol)
    }
    if(re.method == "REML"){
      tau2.re <- metareml(y, s2, tol)
    }
    mu.fe <- y.bar
    se.fe <- sqrt(1/sum(w))
    w.re <- 1/(s2 + tau2.re)
    mu.re <- sum(w.re * y)/sum(w.re)
    se.re <- sqrt(1/sum(w.re))
    if(missing(upp)) upp <- 1
    tau2.upp <- upp * tau2.re
    tau.cand <- seq(from = 0, to = sqrt(tau2.upp), length.out = n.cand)
    tau2.cand <- tau.cand^2
    errs <- matrix(0, I, n.cand)
    for(i in 1:I){
      y.train <- y[-i]
      s2.train <- s2[-i]
      if(re.method == "ML"){
        tau2.re.train <- metaml(y.train, s2.train, tol)
      }
      if(re.method == "REML"){
        tau2.re.train <- metareml(y.train, s2.train, tol)
      }
      for(j in 1:n.cand){
        tau2.temp <- tau2.cand[j]
        w.temp <- 1/(s2.train + tau2.temp)
        mu_i <- sum(w.temp * y.train)/sum(w.temp)
        var_i <- sum(w.temp^2 * (s2.train + tau2.re.train))/(sum(w.temp))^2
        errs[i, j] <- (mu_i - y[i])^2/(var_i + s2[i] + tau2.re.train)
      }
    }
    loss <- sqrt(colMeans(errs))
    opt.idx <- which(loss == min(loss))
    opt.idx <- opt.idx[1] ## If several cases have the same minimize loss, select the first case
    tau2.opt <- tau2.cand[opt.idx]
    tau.opt <- tau.cand[opt.idx]
    w.opt <- 1/(s2 + tau2.opt)
    mu.opt <- sum(w.opt * y)/sum(w.opt)
    var.opt <- sum(w.opt^2 * (s2 + tau2.re))/(sum(w.opt))^2
    out <- NULL
    out$n.study <- I
    out$tau2.re <- tau2.re
    out$I2 <- I2
    out$mu.fe <- mu.fe
    out$se.fe <- se.fe
    out$mu.re <- mu.re
    out$se.re <- se.re
    out$tau2.cand <- tau2.cand
    out$tau.cand <- tau.cand
    out$loss <- loss
    out$tau2.opt <- tau2.opt
    out$tau.opt <- tau.opt ## The estimate of the between-study standard deviation
    out$mu.opt <- mu.opt ## The estimate of the overall effect size
    out$se.opt <- sqrt(var.opt) ## The standard error of the overall effect size estimate
  }
  if(tuning.way == "lambda"){
    if(length(y) != length(s2) | any(s2 < 0))
      stop("error in input data.")
    I <- length(y)
    if(!is.element(lambda.scale, c("log", "linear")))
      stop("lambda.scale must be either ’linear’ or ’log’.")
    if(!missing(lambda) & !missing(n.lambda)){
      if(n.lambda != length(lambda))
        stop("mismatched lambda and n.lambda.")
    }
    if(!missing(lambda)){
      n.lambda <- length(lambda)
    }
    ## If lam.c = 1, the range of lambda is between 0 and lambda_max
    if(missing(lambda)){
      if(missing(n.lambda)) n.lambda <- 100
      lambda <- determine.lambda(y = y, s2 = s2, penalty = penalty,
                                 n.lambda = n.lambda, lambda.scale = lambda.scale, tol = tol, lam.c = lam.c)
    }
    w <- 1/s2
    y.bar <- sum(w*y)/sum(w)
    Q <- sum(w*(y - y.bar)^2)
    I2 <- (Q - (I - 1))/Q
    if(re.method == "ML"){
      tau2.re <- metaml(y, s2, tol)
    }
    if(re.method == "REML"){
      tau2.re <- metareml(y, s2, tol)
    }
    mu.fe <- y.bar
    se.fe <- sqrt(1/sum(w))
    w.re <- 1/(s2 + tau2.re)
    mu.re <- sum(w.re*y)/sum(w.re)
    se.re <- sqrt(1/sum(w.re))
    diff <- matrix(NA, n.lambda, I)
    for(i in 1:I){
      y_i <- y[-i]
      s2_i <- s2[-i]
      w_i <- 1/s2_i
      if(re.method == "ML"){
        tau2.re_i <- metaml(y_i, s2_i, tol)
      }
      if(re.method == "REML"){
        tau2.re_i <- metareml(y_i, s2_i, tol)
      }
      out <- metapen.lambda(y = y_i, s2 = s2_i, lambda = lambda, penalty = penalty,
                            tol = tol)
      mu_i <- out[,"mu"]
      tau2_i <- out[,"tau2"]
      mu.hat.var <- lapply(X = 1:n.lambda, FUN = function(lam) {
        sum((s2_i + tau2.re_i)/(s2_i + tau2_i[lam])^2)/(sum(1/(s2_i + tau2_i[lam])))^2
      })
      mu.hat.var <- unlist(mu.hat.var)
      diffi <- (y[i] - mu_i)^2/(s2[i] + tau2.re_i + mu.hat.var)
      diff[,i] <- diffi
    }
    ## With the full dataset, using metapen.lambda( ) to estimate tau^2 and mu for a given lambda
    if(missing(tau2.ml)){
      full <- metapen.lambda(y = y, s2 = s2, lambda = lambda, penalty = penalty,
                             tol = tol)
    }else{
      full <- metapen.lambda(y = y, s2 = s2, lambda = lambda, penalty = penalty,
                             tau2.ml = tau2.ml, tol = tol)
    }
    mu <- full[, "mu"]
    tau2 <- full[, "tau2"]
    tau<- sqrt(tau2)
    loss <- apply(diff, 1, mean)
    loss <- sqrt(loss)
    opt.idx <- which(loss == min(loss))
    opt.idx <- opt.idx[1] ## If several cases have the same minimize loss, select the first case
    tau2.opt <- tau2[opt.idx]
    tau.opt <- tau[opt.idx]
    w.opt <- 1/(s2 + tau2.opt)
    mu.opt <- sum(w.opt * y)/sum(w.opt)
    var.opt <- sum(w.opt^2 * (s2 + tau2.re))/(sum(w.opt))^2
    out <- NULL
    out$n.study <- I
    out$tau2.re <- tau2.re
    out$I2 <- I2
    out$mu.fe <- mu.fe
    out$se.fe <- se.fe
    out$mu.re <- mu.re
    out$se.re <- se.re
    out$tau2 <- tau2
    out$tau <- tau
    out$loss <- loss
    out$tau2.opt <- tau2.opt
    out$tau.opt <- tau.opt ## The estimate of the between-study standard deviation
    out$mu.opt <- mu.opt ## The estimate of the overall effect size
    out$se.opt <- sqrt(var.opt) ## The standard error of the overall effect size estimate
  }
  return(out)
}




## metaml( ) is used to obtain the ML estimate of the between-study variance.
## arguments: y and s2 represent the observed effect size vector
## and the corresponding within-study variance vector for a meta-analysis;
## tol is the relative convergence tolerance in the optimization.
metaml <- function(y, s2, tol = 10^(-10)) {
  if (length(y) != length(s2) | any(s2 < 0))
    stop("error in the input data.")
  if (var(y) == 0)
    stop(return(0))
  mu.hat <- function(tau2) {
    sum(y/(s2 + tau2))/sum(1/(s2 + tau2))
  }
  mu.hat <- Vectorize(mu.hat)
  target.ml <- function(tau2) {
    mean(log(s2 + tau2) + (y - mu.hat(tau2))^2/(s2 + tau2))
  }
  target.ml <- Vectorize(target.ml)
  target1.ml <- function(tau2) {
    p1 <- mean(1/(s2 + tau2))
    p2 <- mean((y - mu.hat(tau2))^2/(s2 + tau2)^2)
    out <- p1 - p2
    return(out)
  }
  target1.ml <- Vectorize(target1.ml)
  tau2.ml <- optim(par = var(y), fn = target.ml, gr = target1.ml, method = "Brent",
                   lower = 0, upper = 100 * var(y), control = list(reltol = tol))$par
  return(tau2.ml)
}
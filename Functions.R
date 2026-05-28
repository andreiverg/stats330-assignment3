log_likelihood = function(params, the_data){
  
  if(!is.numeric(params)){
    stop("Argument 'params' must be numeric.")
  }
  
  if(length(params) != 3){
    stop("Argument 'params' must be of length 3.")
  }
  
  if(!is.data.frame(the_data)){
    stop("Argument 'the_data' must be a data frame.")
  }
  
  if(!all(c("year", "deaths") %in% names(the_data))){
    stop("Argument 'the_data' must have columns 'year' and 'deaths'.")
  }
  
  lambda1 = params[1]
  lambda2 = params[2]
  tc = params[3]
  
  before = the_data$year < tc
  after = the_data$year >= tc
  
  x1 = the_data$deaths[before]
  x2 = the_data$deaths[after]
  
  loglik1 = sum(
    -lambda1 +
      x1 * log(lambda1) -
      lfactorial(x1)
  )
  
  loglik2 = sum(
    -lambda2 +
      x2 * log(lambda2) -
      lfactorial(x2)
  )
  
  return(loglik1 + loglik2)
}


guess = function(){
  
  lambda1 = runif(1, 0, 5)
  lambda2 = runif(1, 0, 5)
  tc = runif(1, 1851, 1962)
  
  return(c(lambda1, lambda2, tc))
}


guess_and_check = function(the_data){
  
  params = guess()
  
  logl = log_likelihood(params, the_data)
  
  return(
    list(
      params = params,
      logl = logl
    )
  )
}
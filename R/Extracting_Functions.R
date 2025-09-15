# this file provides functions to extract information from simulated data

################################################################################
#finds the quantiles and exception rates for one time step in a day
#' @export
quantileCalculator <- function(rates, observed){
  quant01  <- quantile(rates, 0.01 )[[1]]
  quant025 <- quantile(rates, 0.025)[[1]]
  quant05  <- quantile(rates, 0.05 )[[1]]
  quant10  <- quantile(rates, 0.10 )[[1]]
  
  exceptions01   <- ifelse(quant01  > observed, 1, 0)
  exceptions025  <- ifelse(quant025 > observed, 1, 0)
  exceptions05   <- ifelse(quant05  > observed, 1, 0)
  exceptions10   <- ifelse(quant10  > observed, 1, 0)
  
  return(list(
    "quant01" = quant01,
    "quant025" = quant025,
    "quant05" = quant05,
    "quant10" = quant10,
    "exceptions01" = exceptions01,
    "exceptions025" = exceptions025,
    "exceptions05" = exceptions05,
    "exceptions10" = exceptions10
  ))
}


#finds the quantiles and exception rates for all day
#' @export
quantileExtractor <- function(inputList){
  n <- length(inputList$Data)
  
  quant01 <- rep(NA, n)
  quant025 <- rep(NA, n)
  quant05 <- rep(NA, n)
  quant10 <- rep(NA, n)
  
  exceptions01 <- rep(NA, n)
  exceptions025 <- rep(NA, n)
  exceptions05 <- rep(NA, n)
  exceptions10 <- rep(NA, n)
  
  ex.rates01  <- rep(NA, n)
  ex.rates025 <- rep(NA, n)
  ex.rates05  <- rep(NA, n)
  ex.rates10  <- rep(NA, n)
  
  for(t in 1:n){
    rates <- inputList$Data[[t]]$rates
    observed <- inputList$Data[[t]]$observed
    
    results <- quantileCalculator(rates, observed)
    
    quant01[t] <- results$quant01
    quant025[t] <- results$quant025
    quant05[t] <- results$quant05
    quant10[t] <- results$quant10
    
    exceptions01[t] <- results$exceptions01
    exceptions025[t] <- results$exceptions025
    exceptions05[t] <- results$exceptions05
    exceptions10[t] <- results$exceptions10
  }
  
  ex.rates01  <- sum(exceptions01  == 1)/length(exceptions01)
  ex.rates025 <- sum(exceptions025 == 1)/length(exceptions025)
  ex.rates05  <- sum(exceptions05  == 1)/length(exceptions05)
  ex.rates10  <- sum(exceptions10  == 1)/length(exceptions10)
  
  return(list("quant01" = quant01,
              "quant025" = quant025,
              "quant05" = quant05,
              "quant10" = quant10,
              "exceptions01" = exceptions01,
              "exceptions025" = exceptions025,
              "exceptions05" = exceptions05,
              "exceptions10" = exceptions10,
              "ex.rates01" = ex.rates01,
              "ex.rates025" = ex.rates025,
              "ex.rates05" = ex.rates05,
              "ex.rates10" = ex.rates10
  ))
}

#returns max likelihood and alpha and Garch parameters for all day
#' @export
parameterExtractor <- function(inputList){
  
  n <- length(inputList$Data)
  
  #max likelihood values
  time_fit <- rep(NA, n)
  pos_jump_fit <- rep(NA, n)
  neg_jump_fit <- rep(NA, n)
  
  #alpha parameters
  alpha_stable <- rep(NA, n)
  
  #Garch parameters
  alpha0 <- rep(NA, n)
  alpha1 <- rep(NA, n)
  beta1 <- rep(NA, n)
  
  for(t in 1:n){
    time_fit[t]     <- inputList$Data[[t]]$time_par$value
    pos_jump_fit[t] <- inputList$Data[[t]]$jump_par$positiveJumps$value
    neg_jump_fit[t] <- inputList$Data[[t]]$jump_par$negativeJumps$value
    
    alpha_stable[t] <- inputList$Data[[t]]$jump_par$positiveJumps$parameters[1]
    
    alpha0[t] <- inputList$Data[[t]]$garch[1]
    alpha1[t] <- inputList$Data[[t]]$garch[2]
    beta1[t]  <- inputList$Data[[t]]$garch[3]
  }
  
  return(list("time_fit" = time_fit,
              "pos_jump_fit" = pos_jump_fit,
              "neg_jump_fit" = neg_jump_fit,
              "alpha_stable" = alpha_stable,
              "garch_alpha0" = alpha0,
              "garch_alpha1" = alpha1,
              "garch_beta1" = beta1))
}
#' @export
dataExtractor <- function(dataList, inc){
  
  models_index <- 1
  models <- list()
  
  lenTimeModels <- length(data_day)
  for(i in 1:lenTimeModels){
    
    lenJumpModels <- length(data_day[[i]])
    for(j in 1:lenJumpModels){
      quantileList <- quantileExtractor(dataList[[i]][[j]])
      parameterList <- parameterExtractor(dataList[[i]][[j]])
      
      models[[models_index]] <- list("date" = dataList[[1]][[1]]$data[[1]]$beginTime, 
                                     "inc" = inc, 
                                     "dist_time" = data_day[[i]][[j]]$dist_time,
                                     "dist_jump" = data_day[[i]][[j]]$dist_jump,
                                     "quantiles" = quantileList, 
                                     "parameters" = parameterList)
      models_index <- models_index + 1
    }
  }
  return(models)
}

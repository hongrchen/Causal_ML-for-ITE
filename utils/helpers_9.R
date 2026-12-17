## ---- Data Preparation ------

split_data <- function(data, split){
  data.dev <- sample_frac(data, split, replace = FALSE)
  data.val <- anti_join(data, data.dev) %>% suppressMessages()
  data.dev.tx <- data.dev %>% dplyr::filter(Treatment == "Y") %>% dplyr::select(-Treatment) 
  data.dev.ct <- data.dev %>% dplyr::filter(Treatment == "N") %>% dplyr::select(-Treatment) 
  data.val.tx <- data.val %>% dplyr::filter(Treatment == "Y") %>% dplyr::select(-Treatment) 
  data.val.ct <- data.val %>% dplyr::filter(Treatment == "N") %>% dplyr::select(-Treatment)
  return(list(data.dev.tx = data.dev.tx, data.dev.ct = data.dev.ct, 
              data.val.tx = data.val.tx, data.val.ct = data.val.ct, 
              data.dev = data.dev, data.val = data.val))
}
  
remove_NA_data <- function(data){
  data.dev.tx <- remove_missing(data$data.dev.tx)
  data.dev.ct <- remove_missing(data$data.dev.ct)
  data.val.tx <- remove_missing(data$data.val.tx)
  data.val.ct <- remove_missing(data$data.val.ct)
  data.dev <- remove_missing(data$data.dev)
  data.val <- remove_missing(data$data.val)
  return(list(data.dev.tx = data.dev.tx, data.dev.ct = data.dev.ct, 
              data.val.tx = data.val.tx, data.val.ct = data.val.ct, 
              data.dev = data.dev, data.val = data.val))
}

## ---- Models ------

logis.ITE <- function(data, p){
  variable_names <- paste0("X", 1:p)
  form <- as.formula(paste("Y ~", paste(variable_names, collapse = " + ")))
  
  fit.dev.tx <- glm(form, data = data$data.dev.tx, family = binomial(link = "logit"))
  fit.dev.ct <- glm(form, data = data$data.dev.ct, family = binomial(link = "logit"))
  
  # Predict ITE on derivation sample
  pred.data.dev <- data$data.dev %>% dplyr::select(variable_names)
  pred.dev <- predict(fit.dev.tx, newdata = pred.data.dev, type = "response") -
    predict(fit.dev.ct, newdata = pred.data.dev, type = "response")
  
  # Predict ITE on validation sample
  pred.data.val <- data$data.val %>% dplyr::select(variable_names)
  pred.val <- predict(fit.dev.tx, newdata = pred.data.val, type = "response") -
    predict(fit.dev.ct, newdata = pred.data.val, type = "response")
  
  # generate data
  data.dev.rs <- data$data.dev %>% 
    mutate(ITE = pred.dev, RS = ifelse(ITE < 0, "benefit", "harm")) %>%
    mutate(RS = as.factor(RS))
  
  data.val.rs <- data$data.val %>% 
    mutate(ITE = pred.val, RS = ifelse(ITE < 0, "benefit", "harm")) %>%
    mutate(RS = as.factor(RS))
  
  return(list(data.dev.rs = data.dev.rs, data.val.rs = data.val.rs, 
              model.dev.tx = fit.dev.tx, model.dev.ct = fit.dev.ct))
}




rf.ITE <- function(data, p=p, ntree = 500){
  variable_names <- paste0("X", 1:p)
  form <- as.formula(paste("Y ~", paste(variable_names, collapse = " + ")))
  data$data.dev.tx <- data$data.dev.tx %>% mutate(Y = as.factor(Y))
  data$data.dev.ct <- data$data.dev.ct %>% mutate(Y = as.factor(Y))
  
  # Train model
  fit.dev.tx <- randomForest(form, data = data$data.dev.tx, ntree=ntree, mtry = 10)
  fit.dev.ct <- randomForest(form, data = data$data.dev.ct, ntree=ntree, mtry = 10)
  
  # Predict ITE on derivation sample
  pred.data.dev <- data$data.dev %>% dplyr::select(variable_names)
  pred.dev <- predict(fit.dev.tx, newdata = pred.data.dev, type = "prob")[,"1"] -
    predict(fit.dev.ct, newdata = pred.data.dev, type = "prob")[,"1"]
  
  # Predict ITE on validation sample
  pred.data.val <- data$data.val %>% dplyr::select(-c("Treatment","Y"))
  pred.val <- predict(fit.dev.tx, newdata = pred.data.val, type = "prob")[,"1"] -
    predict(fit.dev.ct, newdata = pred.data.val, type = "prob")[,"1"]
  
  # generate data
  data.dev.rs <- data$data.dev %>% 
    mutate(ITE = pred.dev, RS = ifelse(ITE < 0, "benefit", "harm")) %>%
    mutate(RS = as.factor(RS))
  
  data.val.rs <- data$data.val %>% 
    mutate(ITE = pred.val, RS = ifelse(ITE < 0, "benefit", "harm")) %>%
    mutate(RS = as.factor(RS))
  
  return(list(data.dev.rs = data.dev.rs, data.val.rs = data.val.rs, 
              model.dev.tx = fit.dev.tx, model.dev.ct = fit.dev.ct))
}


svm.ITE <- function(data, p=p){
  # Train model
  variable_names <- paste0("X", 1:p)
  form <- as.formula(paste("Y ~", paste(variable_names, collapse = " + ")))
  fit.dev.tx <- svm(form, data = data$data.dev.tx, scale = F, 
                    type = "C-classification", kernel = "linear", cost = 5, probability = T)
  fit.dev.ct <- svm(form, data = data$data.dev.ct, scale = F, 
                    type = "C-classification", kernel = "linear", cost = 5, probability = T)
  
  # Predict ITE on derivation sample
  pred.data.dev <- data$data.dev %>% dplyr::select(-c("Treatment","Y"))
  pred.dev <- attr(predict(fit.dev.tx, newdata = pred.data.dev, probability = T),"probabilities")[,"1"] -
    attr(predict(fit.dev.ct, newdata = pred.data.dev, probability = T),"probabilities")[,"1"]
  
  # Predict ITE on validation sample
  pred.data.val <- data$data.val %>% dplyr::select(-c("Treatment","Y"))
  pred.val <- attr(predict(fit.dev.tx, newdata = pred.data.val, probability = T),"probabilities")[,"1"] -
    attr(predict(fit.dev.ct, newdata = pred.data.val, probability = T),"probabilities")[,"1"]
  
  # generate data
  data.dev.rs <- data$data.dev %>% 
    mutate(ITE = pred.dev, RS = ifelse(ITE < 0, "benefit", "harm")) %>%
    mutate(RS = as.factor(RS))
  
  data.val.rs <- data$data.val %>% 
    mutate(ITE = pred.val, RS = ifelse(ITE < 0, "benefit", "harm")) %>%
    mutate(RS = as.factor(RS))
  
  return(list(data.dev.rs = data.dev.rs, data.val.rs = data.val.rs, 
              model.dev.tx = fit.dev.tx, model.dev.ct = fit.dev.ct))
}


cf.ITE <- function(data, p=p){
  # covariates
  variables <- c(paste0("X", 1:p))
  X.dm <- model.matrix(~ . - 1, data = data$data.dev[,variables]) # create all dummy variables without leading to multicollinearity
  
  # treatment
  W.num <- as.numeric(data$data.dev$Treatment)-1
  
  # Train model
  fit.dev <- causal_forest(X = X.dm, 
                           Y = data$data.dev$Y, 
                           W = W.num, # treatment assignment
                           W.hat = 0.5,
                           num.trees = 2000)
  
  # Predict ITE on derivation sample
  pred.dev <- predict(fit.dev, newdata = X.dm)$predictions # fit.dev$predictions is equivalent to predict(fit.dev)$predictions, which calculates OOB predictions
  
  # Predict ITE on validation sample
  new.X.dm <- model.matrix(~ . - 1, data = data$data.val[,variables])
  pred.val <- predict(fit.dev, newdata = new.X.dm)$predictions
  
  # generate data
  data.dev.rs <- data$data.dev %>% 
    mutate(ITE = pred.dev, RS = ifelse(ITE < 0, "benefit", "harm")) %>%
    mutate(RS = as.factor(RS))
  
  data.val.rs <- data$data.val %>% 
    mutate(ITE = pred.val, RS = ifelse(ITE < 0, "benefit", "harm")) %>%
    mutate(RS = as.factor(RS))
  
  return(list(data.dev.rs = data.dev.rs, data.val.rs = data.val.rs, 
              model.dev = fit.dev))
}





logis.pen.2arm.ITE <- function(data, p=p, alpha = 0.9){
  # covariates transformation
  variables <- c(paste0("X", 1:p))
  x.dev.tx <- model.matrix(~ . - 1, data = data$data.dev.tx[,variables])
  x.dev.ct <- model.matrix(~ . - 1, data = data$data.dev.ct[,variables])
  x.dev <- model.matrix(~ . - 1, data = data$data.dev[,variables])
  x.val <- model.matrix(~ . - 1, data = data$data.val[,variables])
  y.dev.tx <- factor(data$data.dev.tx$Y, levels = c(0,1), labels = c(0,1))
  y.dev.ct <- factor(data$data.dev.ct$Y, levels = c(0,1), labels = c(0,1))
  
  
  # Train model
  cv.lasso.tx <- cv.glmnet(x = x.dev.tx, y = y.dev.tx, alpha = alpha, type.measure = "auc", family = "binomial")
  cv.lasso.ct <- cv.glmnet(x = x.dev.ct, y = y.dev.ct, alpha = alpha, type.measure = "auc", family = "binomial")
  fit.dev.tx <- glmnet(x = x.dev.tx, y = y.dev.tx, alpha = alpha, family = "binomial",
                       lambda = cv.lasso.tx$lambda.min)
  fit.dev.ct <- glmnet(x = x.dev.ct, y = y.dev.ct, alpha = alpha, family = "binomial",
                       lambda = cv.lasso.ct$lambda.min)
  
  # Predict ITE on derivation sample
  pred.dev <- predict(fit.dev.tx, x.dev, type = "response") -
    predict(fit.dev.ct, x.dev, type = "response")
  
  # Predict ITE on validation sample
  pred.val <- predict(fit.dev.tx, x.val, type = "response") -
    predict(fit.dev.ct, x.val, type = "response")
  
  # generate data
  data.dev.rs <- data$data.dev %>% 
    mutate(ITE = pred.dev[,'s0'], RS = ifelse(ITE < 0, "benefit", "harm")) %>%
    mutate(RS = as.factor(RS))
  
  data.val.rs <- data$data.val %>% 
    mutate(ITE = pred.val[,'s0'], RS = ifelse(ITE < 0, "benefit", "harm")) %>%
    mutate(RS = as.factor(RS))
  
  return(list(data.dev.rs = data.dev.rs, data.val.rs = data.val.rs, 
              model.dev.tx = fit.dev.tx, model.dev.ct = fit.dev.ct))
}




logis.pen.global.ITE <- function(data, p=p, alpha = 0.5){
  # data transformation
  variables <- c(paste0("X", 1:p))
  interaction_terms <- paste("Treatment:(", paste(variables, collapse = " + "), ")")
  main_effects <- paste(variables, collapse = " + ")
  formula <- as.formula(paste("Y ~", interaction_terms, "+", main_effects, "- 1"))
  x.dev <- model.matrix(formula, data = data$data.dev)
  x.val <- model.matrix(formula, data = data$data.val)
  y.dev <- factor(data$data.dev$Y, levels = c(0,1), labels = c(0,1))
  
  # Train model
  cv.lasso <- cv.glmnet(x = x.dev, y = y.dev, alpha = alpha, type.measure = "auc", family = "binomial")
  fit.dev <- glmnet(x = x.dev, y = y.dev, alpha = alpha, family = "binomial",
                    lambda = cv.lasso$lambda.min)
  
  # Predict ITE on derivation sample
  pred.data.dev.tx <- data$data.dev %>% mutate(Treatment = "Y", Treatment = factor(Treatment, levels = c("N","Y"), labels = c("N","Y")))
  pred.data.dev.ct <- data$data.dev %>% mutate(Treatment = "N", Treatment = factor(Treatment, levels = c("N","Y"), labels = c("N","Y")))
  x.dev.tx <- model.matrix(formula, data = pred.data.dev.tx)
  x.dev.ct <- model.matrix(formula, data = pred.data.dev.ct)
  pred.dev <- predict(fit.dev, x.dev.tx, type = "response") -
    predict(fit.dev, x.dev.ct, type = "response")
  
  # Predict ITE on validation sample
  pred.data.val.tx <- data$data.val %>% mutate(Treatment = "Y", Treatment = factor(Treatment, levels = c("N","Y"), labels = c("N","Y")))
  pred.data.val.ct <- data$data.val %>% mutate(Treatment = "N", Treatment = factor(Treatment, levels = c("N","Y"), labels = c("N","Y")))
  x.val.tx <- model.matrix(formula, data = pred.data.val.tx)
  x.val.ct <- model.matrix(formula, data = pred.data.val.ct)
  pred.val <- predict(fit.dev, x.val.tx, type = "response") -
    predict(fit.dev, x.val.ct, type = "response")
  
  # generate data
  data.dev.rs <- data$data.dev %>% 
    mutate(ITE = pred.dev[,'s0'], RS = ifelse(ITE < 0, "benefit", "harm")) %>%
    mutate(RS = as.factor(RS))
  
  data.val.rs <- data$data.val %>% 
    mutate(ITE = pred.val[,'s0'], RS = ifelse(ITE < 0, "benefit", "harm")) %>%
    mutate(RS = as.factor(RS))
  
  return(list(data.dev.rs = data.dev.rs, data.val.rs = data.val.rs, 
              model.dev = fit.dev))
}


# change Y to factor doesn't affect the results
m4u.ITE <- function(data){
  # base model
  bmod <- glm(Y ~ Treatment, data = data$data.dev, family = binomial(link = "logit"))

  # personalized models
  fit.dev.model <- pmforest(bmod, ntree = 100,
                      perturb = list(replace = FALSE, fraction = 0.632))
  # (1) return the model objects
  fit.dev <- pmodel(x = fit.dev.model, newdata = data$data.dev, OOB = FALSE, fun = identity)
  # (2) return prediction for derivation data
  pred.dev <- pmodel(x = fit.dev.model, newdata = data$data.dev, OOB = FALSE, fun = coef)
  # (3) return predictions for validation data
  pred.val <- pmodel(x = fit.dev.model, newdata = data$data.val, OOB = FALSE, fun = coef)


  # generate data
  data.dev.rs <- data$data.dev %>%
    mutate(ITE = pred.dev[,"TY"], RS = ifelse(ITE < 0, "benefit", "harm")) %>%
    mutate(RS = as.factor(RS))

  data.val.rs <- data$data.val %>%
    mutate(ITE = pred.val[,"TY"], RS = ifelse(ITE < 0, "benefit", "harm")) %>%
    mutate(RS = as.factor(RS))


  return(list(data.dev.rs = data.dev.rs, data.val.rs = data.val.rs,
              model.dev = fit.dev, base.model = bmod))

}


## ---- Calculate ATE -----
calc.ATE <- function(data){
  data <- as.data.frame(data)
  model <- glm(Y ~ Treatment, data = data, family = binomial(link = "logit"))
  ATE1 <- predict(model, newdata = data.frame(Treatment = "Y"), type = "response") - predict(model, newdata = data.frame(Treatment = "N"), type = "response")
  ATE2 <- mean(data$Y[data$Treatment == "Y"], na.rm = T) -
    mean(data$Y[data$Treatment == "N"], na.rm = T)

  return(data.frame(ATE1 = ATE1, ATE2 = ATE2))
}

calc.ATE.Odds <- function(data, log.odds = Treatment){
  data <- as.data.frame(data)
  model <- glm(Y ~ Treatment, data = data, family = binomial(link = "logit"))
  if (!log.odds){
    ATE.odds <- exp(coef(model)[2])
    ATE.lb <- exp(suppressMessages(confint(model)[2,1]))
    ATE.ub <- exp(suppressMessages(confint(model)[2,2]))
  } else {
    ATE.odds <- coef(model)[2]
    ATE.lb <- suppressMessages(confint(model)[2,1])
    ATE.ub <- suppressMessages(confint(model)[2,2])
  }
  return(data.frame(ATE.odds = ATE.odds, ATE.lb = ATE.lb, ATE.ub = ATE.ub, 
                    n.total = nrow(data), 
                    n.tr = sum(data$Treatment == "Y"), n.ct = sum(data$Treatment == "N")))
}

calc.ATE.RR <- function(data){
  data <- as.data.frame(data)
  model <- glm(Y ~ Treatment, data = data, family = quasipoisson(link = "log"))
    ATE.odds <- exp(coef(model)[2])
    ATE.lb <- exp(suppressMessages(confint(model)[2,1]))
    ATE.ub <- exp(suppressMessages(confint(model)[2,2]))
  return(data.frame(ATE.odds = ATE.odds, ATE.lb = ATE.lb, ATE.ub = ATE.ub, 
                    n.total = nrow(data), 
                    n.tr = sum(data$Treatment == "Y"), n.ct = sum(data$Treatment == "N")))
}


## ---- Benefit-Harm Group Study ------

logis_model_bh <- function(data, group="", sample="") {
  # Filter data for the specified group
  group_data <- data %>% dplyr::filter(RS == group)
  
  # Fit logistic regression model
  model <- glm(Y ~ Treatment, data = group_data, family = binomial(link = "logit"))
  
  # Create a data frame with estimates
  estimates_df <- data.frame(
    coef = coef(model)[2],
    RS = group,
    pval = summary(model)$coefficients[2, 4],
    signif = stars.pval(summary(model)$coefficients[2, 4]),
    sample = sample
  )
  
  return(list(estimates = estimates_df, model = model))
}


bh_repeat_exp <-  function(split = 2/3, n=1000, model = "logistic", p=p, model_data = IST.dataset.clean){
  bh.est <- data.frame()
  pbar <- progress_bar$new(format = "(:spin) [:bar] :percent [Elapsed time: :elapsedfull || Estimated time remaining: :eta]",
                           total = n,
                           complete = "=",   # Completion bar character
                           incomplete = "-", # Incomplete bar character
                           current = ">",    # Current bar character
                           clear = FALSE,    # If TRUE, clears the bar when finish
                           width = 100)
  for (i in 1:n){
    splitted.data <- split_data(model_data, split)
    compl.data <- remove_NA_data(splitted.data)
    if (model == "logistic"){
      results <- logis.ITE(compl.data,p=p)}
    else if (model == "random forest"){
      results <- rf.ITE(compl.data,p=p)}
    else if (model == "svm"){
      results <- svm.ITE(compl.data)}
    else if (model == "causal forest"){
      results <- cf.ITE(compl.data,p=p)}
    else if (model == "logistic penal 2 arm"){
      results <- logis.pen.2arm.ITE(compl.data)}
    else if (model == "logistic penal global"){
      results <- logis.pen.global.ITE(compl.data)}
    else if (model == "model4you"){
      results <- m4u.ITE(compl.data)}
    else {
      stop("Invalid model")
    }
    b.dev.est <- logis_model_bh(results$data.dev.rs, group = "benefit", sample = "derivation")
    h.dev.est <- logis_model_bh(results$data.dev.rs, group = "harm", sample = "derivation")
    b.val.est <- logis_model_bh(results$data.val.rs, group = "benefit", sample = "validation")
    h.val.est <- logis_model_bh(results$data.val.rs, group = "harm", sample = "validation")
    bh.est <- rbind(bh.est, b.dev.est$estimates, h.dev.est$estimates, b.val.est$estimates, h.val.est$estimates, make.row.names=F)
    pbar$tick()
    Sys.sleep(0.01)
  }
  
  bh.est <- bh.est %>% mutate(RS = as.factor(RS), sample = as.factor(sample))
  return(bh.est)
}


# support functions for 02_complementary_IST.Rmd

## ---- Data Preparation ------

split_data <- function(data, split){
  data.dev <- sample_frac(data, split, replace = FALSE)
  data.val <- anti_join(data, data.dev) %>% suppressMessages()
  data.dev.tx <- data.dev %>% dplyr::filter(RXASP == "Y") %>% dplyr::select(-RXASP) 
  data.dev.ct <- data.dev %>% dplyr::filter(RXASP == "N") %>% dplyr::select(-RXASP) 
  data.val.tx <- data.val %>% dplyr::filter(RXASP == "Y") %>% dplyr::select(-RXASP) 
  data.val.ct <- data.val %>% dplyr::filter(RXASP == "N") %>% dplyr::select(-RXASP)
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

logis.ITE <- function(data){
  # Train model
  form <- OUTCOME6M ~ ns(AGE, df=3) + ns(RDELAY, df=3) + ns(RSBP, df=3) + SEX + RCT + RVISINF + RATRIAL + RASP3 + RDEF1 + RDEF2 + RDEF3 + RDEF4 + RDEF5 + RDEF6 + RDEF7 + RDEF8 + RCONSC + STYPE + REGION
  fit.dev.tx <- glm(form, data = data$data.dev.tx, family = binomial(link = "logit"))
  fit.dev.ct <- glm(form, data = data$data.dev.ct, family = binomial(link = "logit"))
  
  # Predict ITE on derivation sample
  pred.data.dev <- data$data.dev %>% dplyr::select(-c("RXASP","OUTCOME6M"))
  pred.dev <- predict(fit.dev.tx, newdata = pred.data.dev, type = "response") -
    predict(fit.dev.ct, newdata = pred.data.dev, type = "response")
  
  # Predict ITE on validation sample
  pred.data.val <- data$data.val %>% dplyr::select(-c("RXASP","OUTCOME6M"))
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


geo.logis.ITE <- function(data){
  # Train model
  form <- OUTCOME6M ~ ns(AGE, df=3) + ns(RDELAY, df=3) + ns(RSBP, df=3) + SEX + RCT + RVISINF + RATRIAL + RASP3 + RDEF1 + RDEF2 + RDEF3 + RDEF4 + RDEF5 + RDEF6 + RDEF7 + RDEF8 + RCONSC + STYPE
  fit.dev.tx <- glm(form, data = data$data.dev.tx, family = binomial(link = "logit"))
  fit.dev.ct <- glm(form, data = data$data.dev.ct, family = binomial(link = "logit"))
  
  # Predict ITE on derivation sample
  pred.data.dev <- data$data.dev %>% dplyr::select(-c("RXASP","OUTCOME6M"))
  y.dev.tx <- predict(fit.dev.tx, newdata = pred.data.dev, type = "response")
  y.dev.ct <- predict(fit.dev.ct, newdata = pred.data.dev, type = "response")
  pred.dev <- y.dev.tx - y.dev.ct
  
  # Predict ITE on validation sample
  pred.data.val <- data$data.val %>% dplyr::select(-c("RXASP","OUTCOME6M"))
  y.val.tx <- predict(fit.dev.tx, newdata = pred.data.val, type = "response")
  y.val.ct <- predict(fit.dev.ct, newdata = pred.data.val, type = "response")
  pred.val <- y.val.tx - y.val.ct
  
  # generate data
  data.dev.rs <- data$data.dev %>% 
    mutate(ITE = pred.dev, 
           y.tx = y.dev.tx, 
           y.ct = y.dev.ct,
           RS = ifelse(ITE < 0, "benefit", "harm")) %>%
    mutate(RS = as.factor(RS))
  
  data.val.rs <- data$data.val %>% 
    mutate(ITE = pred.val, 
           y.tx = y.val.tx,
           y.ct = y.val.ct,
           RS = ifelse(ITE < 0, "benefit", "harm")) %>%
    mutate(RS = as.factor(RS))
  
  return(list(data.dev.rs = data.dev.rs, data.val.rs = data.val.rs, 
              model.dev.tx = fit.dev.tx, model.dev.ct = fit.dev.ct))
}



rf.ITE <- function(data){
  # Train model
  fit.dev.tx <- randomForest(as.factor(OUTCOME6M) ~ ., data = data$data.dev.tx, ntree=500)
  fit.dev.ct <- randomForest(as.factor(OUTCOME6M) ~ ., data = data$data.dev.ct, ntree=500)
  
  # Predict ITE on derivation sample
  pred.data.dev <- data$data.dev %>% dplyr::select(-c("RXASP","OUTCOME6M"))
  y.dev.tx <- predict(fit.dev.tx, newdata = pred.data.dev, type = "prob")[,"1"]
  y.dev.ct <- predict(fit.dev.ct, newdata = pred.data.dev, type = "prob")[,"1"]
  pred.dev <- y.dev.tx - y.dev.ct
  
  # Predict ITE on validation sample
  pred.data.val <- data$data.val %>% dplyr::select(-c("RXASP","OUTCOME6M"))
  y.val.tx <- predict(fit.dev.tx, newdata = pred.data.val, type = "prob")[,"1"]
  y.val.ct <- predict(fit.dev.ct, newdata = pred.data.val, type = "prob")[,"1"]
  pred.val <- y.val.tx - y.val.ct
  
  # generate data
  data.dev.rs <- data$data.dev %>% 
    mutate(ITE = pred.dev, 
           y.tx = y.dev.tx,
           y.ct = y.dev.ct,
           RS = ifelse(ITE < 0, "benefit", "harm")) %>%
    mutate(RS = as.factor(RS))
  
  data.val.rs <- data$data.val %>% 
    mutate(ITE = pred.val, 
           y.tx = y.val.tx,
           y.ct = y.val.ct,
           RS = ifelse(ITE < 0, "benefit", "harm")) %>%
    mutate(RS = as.factor(RS))
  
  return(list(data.dev.rs = data.dev.rs, data.val.rs = data.val.rs, 
              model.dev.tx = fit.dev.tx, model.dev.ct = fit.dev.ct))
}

svm.ITE <- function(data){
  # Train model
  fit.dev.tx <- svm(OUTCOME6M ~ ., data = data$data.dev.tx, scale = F, 
                    type = "C-classification", kernel = "linear", cost = 5, probability = T)
  fit.dev.ct <- svm(OUTCOME6M ~ ., data = data$data.dev.ct, scale = F, 
                    type = "C-classification", kernel = "linear", cost = 5, probability = T)
  
  # Predict ITE on derivation sample
  pred.data.dev <- data$data.dev %>% dplyr::select(-c("RXASP","OUTCOME6M"))
  y.dev.tx <- attr(predict(fit.dev.tx, newdata = pred.data.dev, probability = T),"probabilities")[,"1"]
  y.dev.ct <- attr(predict(fit.dev.ct, newdata = pred.data.dev, probability = T),"probabilities")[,"1"]
  pred.dev <- y.dev.tx - y.dev.ct
  
  # Predict ITE on validation sample
  pred.data.val <- data$data.val %>% dplyr::select(-c("RXASP","OUTCOME6M"))
  y.val.tx <- attr(predict(fit.dev.tx, newdata = pred.data.val, probability = T),"probabilities")[,"1"]
  y.val.ct <- attr(predict(fit.dev.ct, newdata = pred.data.val, probability = T),"probabilities")[,"1"]
  pred.val <- y.val.tx - y.val.ct
  
  # generate data
  data.dev.rs <- data$data.dev %>% 
    mutate(ITE = pred.dev, 
           y.tx = y.dev.tx,
           y.ct = y.dev.ct,
           RS = ifelse(ITE < 0, "benefit", "harm")) %>%
    mutate(RS = as.factor(RS))
  
  data.val.rs <- data$data.val %>% 
    mutate(ITE = pred.val, 
           y.tx = y.val.tx,
           y.ct = y.val.ct,
           RS = ifelse(ITE < 0, "benefit", "harm")) %>%
    mutate(RS = as.factor(RS))
  
  return(list(data.dev.rs = data.dev.rs, data.val.rs = data.val.rs, 
              model.dev.tx = fit.dev.tx, model.dev.ct = fit.dev.ct))
}


geo.xgboost.ITE <- function(data){
  data.dev.tx <- model.matrix(~ . - 1, data = data$data.dev.tx[,c(1:18)])
  data.dev.ct <- model.matrix(~ . - 1, data = data$data.dev.ct[,c(1:18)])
  data.dev <- model.matrix(~ . - 1, data = data$data.dev[,c(2:19)])
  data.val <- model.matrix(~ . - 1, data = data$data.val[,c(2:19)])
  
  # Train model
  fit.dev.tx <- xgboost(
    data = data.dev.tx,
    label = data$data.dev.tx$OUTCOME6M,
    max_depth = 6,
    eta = 0.6,
    nthread = 2,
    nrounds = 6,
    objective = "binary:logistic"
  )
  fit.dev.ct <- xgboost(
    data = data.dev.ct,
    label = data$data.dev.ct$OUTCOME6M,
    max_depth = 6,
    eta = 0.6,
    nthread = 2,
    nrounds = 6,
    objective = "binary:logistic"
  )
  
  # Predict ITE on derivation sample
  y.dev.tx <- predict(fit.dev.tx, data.dev)
  y.dev.ct <- predict(fit.dev.ct, data.dev)
  pred.dev <- y.dev.tx - y.dev.ct
  
  # Predict ITE on validation sample
  y.val.tx <- predict(fit.dev.tx, data.val)
  y.val.ct <- predict(fit.dev.ct, data.val)
  pred.val <- y.val.tx - y.val.ct
  
  # generate data
  data.dev.rs <- data$data.dev %>% 
    mutate(ITE = pred.dev, 
           y.tx = y.dev.tx,
           y.ct = y.dev.ct,
           RS = ifelse(ITE < 0, "benefit", "harm")) %>%
    mutate(RS = as.factor(RS))
  
  data.val.rs <- data$data.val %>% 
    mutate(ITE = pred.val, 
           y.tx = y.val.tx,
           y.ct = y.val.ct,
           RS = ifelse(ITE < 0, "benefit", "harm")) %>%
    mutate(RS = as.factor(RS))
  
  return(list(data.dev.rs = data.dev.rs, data.val.rs = data.val.rs, 
              model.dev.tx = fit.dev.tx, model.dev.ct = fit.dev.ct))
}


cf.ITE <- function(data){
  # covariates
  X.dm <- model.matrix(~ . - 1, data = data$data.dev[,c(2:20)]) # create all dummy variables without leading to multicollinearity
  
  # treatment
  W.num <- as.numeric(data$data.dev$RXASP)-1 # "N" -> 0, "Y" -> 1
  
  # Train model
  fit.dev <- causal_forest(X = X.dm, 
                           Y = data$data.dev$OUTCOME6M, 
                           W = W.num, # treatment assignment
                           W.hat = 0.5,
                           num.trees = 2000,
                           honesty = TRUE, 
                           tune.parameters = "all")
  
  # Predict ITE on derivation sample
  pred.dev <- predict(fit.dev, newdata = X.dm)$predictions # fit.dev$predictions is equivalent to predict(fit.dev)$predictions, which calculates OOB predictions
  
  # Predict ITE on validation sample
  new.X.dm <- model.matrix(~ . - 1, data = data$data.val[,c(2:20)])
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



geo.cf.ITE <- function(data){
  # covariates
  X.dm <- model.matrix(~ . - 1, data = data$data.dev[,c(2:19)]) # create all dummy variables without leading to multicollinearity
  
  # treatment
  W.num <- as.numeric(data$data.dev$RXASP)-1 # "N" -> 0, "Y" -> 1
  
  # Train model
  fit.dev <- causal_forest(X = X.dm, 
                           Y = data$data.dev$OUTCOME6M, 
                           W = W.num, # treatment assignment
                           W.hat = 0.5,
                           num.trees = 2000,
                           honesty = TRUE, 
                           tune.parameters = "all")
  
  # Predict ITE on derivation sample
  pred.dev <- predict(fit.dev, newdata = X.dm)$predictions # fit.dev$predictions is equivalent to predict(fit.dev)$predictions, which calculates OOB predictions
  
  # Predict ITE on validation sample
  new.X.dm <- model.matrix(~ . - 1, data = data$data.val[,c(2:19)])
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

logis.global.te.ITE <- function(data){
  # Train model
  form <- OUTCOME6M ~ RXASP + ns(AGE, df=3) + ns(RDELAY, df=3) + ns(RSBP, df=3) + SEX + RCT + RVISINF + RATRIAL + RASP3 + RDEF1 + RDEF2 + RDEF3 + RDEF4 + RDEF5 + RDEF6 + RDEF7 + RDEF8 + RCONSC + STYPE + REGION
  fit.dev <- glm(form, data = data$data.dev, family = binomial(link = "logit"))
  
  # Predict ITE on derivation sample
  pred.data.dev.tx <- data$data.dev %>% dplyr::select(-c("RXASP","OUTCOME6M")) %>% mutate(RXASP = "Y", RXASP = factor(RXASP, levels = c("N","Y"), labels = c("N","Y")))
  pred.data.dev.ct <- data$data.dev %>% dplyr::select(-c("RXASP","OUTCOME6M")) %>% mutate(RXASP = "N", RXASP = factor(RXASP, levels = c("N","Y"), labels = c("N","Y")))
  y.dev.tx <- predict(fit.dev, newdata = pred.data.dev.tx, type = "response")
  y.dev.ct <- predict(fit.dev, newdata = pred.data.dev.ct, type = "response")
  pred.dev <- y.dev.tx - y.dev.ct
  
  # Predict ITE on validation sample
  pred.data.val.tx <- data$data.val %>% dplyr::select(-c("RXASP","OUTCOME6M")) %>% mutate(RXASP = "Y", RXASP = factor(RXASP, levels = c("N","Y"), labels = c("N","Y")))
  pred.data.val.ct <- data$data.val %>% dplyr::select(-c("RXASP","OUTCOME6M")) %>% mutate(RXASP = "N", RXASP = factor(RXASP, levels = c("N","Y"), labels = c("N","Y")))
  y.val.tx <- predict(fit.dev, newdata = pred.data.val.tx, type = "response")
  y.val.ct <- predict(fit.dev, newdata = pred.data.val.ct, type = "response")
  pred.val <- y.val.tx - y.val.ct
  
  # generate data
  data.dev.rs <- data$data.dev %>% 
    mutate(ITE = pred.dev, 
           y.tx = y.dev.tx,
           y.ct = y.dev.ct,
           RS = ifelse(ITE < 0, "benefit", "harm")) %>%
    mutate(RS = as.factor(RS))
  
  data.val.rs <- data$data.val %>% 
    mutate(ITE = pred.val, 
           y.tx = y.val.tx,
           y.ct = y.val.ct,
           RS = ifelse(ITE < 0, "benefit", "harm")) %>%
    mutate(RS = as.factor(RS))
  
  return(list(data.dev.rs = data.dev.rs, data.val.rs = data.val.rs, 
              model.dev = fit.dev))
}

geo.logis.global.te.ITE <- function(data){
  # Train model
  form <- OUTCOME6M ~ RXASP + ns(AGE, df=3) + ns(RDELAY, df=3) + ns(RSBP, df=3) + SEX + RCT + RVISINF + RATRIAL + RASP3 + RDEF1 + RDEF2 + RDEF3 + RDEF4 + RDEF5 + RDEF6 + RDEF7 + RDEF8 + RCONSC + STYPE
  fit.dev <- glm(form, data = data$data.dev, family = binomial(link = "logit"))
  
  # Predict ITE on derivation sample
  pred.data.dev.tx <- data$data.dev %>% dplyr::select(-c("RXASP","OUTCOME6M")) %>% mutate(RXASP = "Y", RXASP = factor(RXASP, levels = c("N","Y"), labels = c("N","Y")))
  pred.data.dev.ct <- data$data.dev %>% dplyr::select(-c("RXASP","OUTCOME6M")) %>% mutate(RXASP = "N", RXASP = factor(RXASP, levels = c("N","Y"), labels = c("N","Y")))
  y.dev.tx <- predict(fit.dev, newdata = pred.data.dev.tx, type = "response")
  y.dev.ct <- predict(fit.dev, newdata = pred.data.dev.ct, type = "response")
  pred.dev <- y.dev.tx - y.dev.ct
  
  # Predict ITE on validation sample
  pred.data.val.tx <- data$data.val %>% dplyr::select(-c("RXASP","OUTCOME6M")) %>% mutate(RXASP = "Y", RXASP = factor(RXASP, levels = c("N","Y"), labels = c("N","Y")))
  pred.data.val.ct <- data$data.val %>% dplyr::select(-c("RXASP","OUTCOME6M")) %>% mutate(RXASP = "N", RXASP = factor(RXASP, levels = c("N","Y"), labels = c("N","Y")))
  y.val.tx <- predict(fit.dev, newdata = pred.data.val.tx, type = "response")
  y.val.ct <- predict(fit.dev, newdata = pred.data.val.ct, type = "response")
  pred.val <- y.val.tx - y.val.ct
  
  # generate data
  data.dev.rs <- data$data.dev %>% 
    mutate(ITE = pred.dev, 
           y.tx = y.dev.tx,
           y.ct = y.dev.ct,
           RS = ifelse(ITE < 0, "benefit", "harm")) %>%
    mutate(RS = as.factor(RS))
  
  data.val.rs <- data$data.val %>% 
    mutate(ITE = pred.val, 
           y.tx = y.val.tx,
           y.ct = y.val.ct,
           RS = ifelse(ITE < 0, "benefit", "harm")) %>%
    mutate(RS = as.factor(RS))
  
  return(list(data.dev.rs = data.dev.rs, data.val.rs = data.val.rs, 
              model.dev = fit.dev))
}


logis.pen.2arm.ITE <- function(data){
  # covariates transformation
  x.dev.tx <- model.matrix(~ . - 1, data = data$data.dev.tx[,c(1:19)])
  x.dev.ct <- model.matrix(~ . - 1, data = data$data.dev.ct[,c(1:19)])
  x.dev <- model.matrix(~ . - 1, data = data$data.dev[,c(2:20)])
  x.val <- model.matrix(~ . - 1, data = data$data.val[,c(2:20)])
  y.dev.tx <- factor(data$data.dev.tx$OUTCOME6M, levels = c(0,1), labels = c(0,1))
  y.dev.ct <- factor(data$data.dev.ct$OUTCOME6M, levels = c(0,1), labels = c(0,1))
  
  
  # Train model
  alpha <- 0.9
  cv.lasso.tx <- cv.glmnet(x = x.dev.tx, y = y.dev.tx, alpha = alpha, type.measure = "auc", family = "binomial")
  cv.lasso.ct <- cv.glmnet(x = x.dev.ct, y = y.dev.ct, alpha = alpha, type.measure = "auc", family = "binomial")
  fit.dev.tx <- glmnet(x = x.dev.tx, y = y.dev.tx, alpha = alpha, family = "binomial",
                       lambda = cv.lasso.tx$lambda.min)
  fit.dev.ct <- glmnet(x = x.dev.ct, y = y.dev.ct, alpha = alpha, family = "binomial",
                       lambda = cv.lasso.ct$lambda.min)
  
  # Predict ITE on derivation sample
  y.dev.tx <- predict(fit.dev.tx, x.dev, type = "response")
  y.dev.ct <- predict(fit.dev.ct, x.dev, type = "response")
  pred.dev <- y.dev.tx - y.dev.ct
  
  # Predict ITE on validation sample
  y.val.tx <- predict(fit.dev.tx, x.val, type = "response")
  y.val.ct <- predict(fit.dev.ct, x.val, type = "response")
  pred.val <- y.val.tx - y.val.ct
  
  # generate data
  data.dev.rs <- data$data.dev %>% 
    mutate(ITE = pred.dev[,'s0'], 
           y.tx = y.dev.tx[,'s0'],
           y.ct = y.dev.ct[,'s0'],
           RS = ifelse(ITE < 0, "benefit", "harm")) %>%
    mutate(RS = as.factor(RS))
  
  data.val.rs <- data$data.val %>% 
    mutate(ITE = pred.val[,'s0'], 
           y.tx = y.val.tx[,'s0'],
           y.ct = y.val.ct[,'s0'],
           RS = ifelse(ITE < 0, "benefit", "harm")) %>%
    mutate(RS = as.factor(RS))
  
  return(list(data.dev.rs = data.dev.rs, data.val.rs = data.val.rs, 
              model.dev.tx = fit.dev.tx, model.dev.ct = fit.dev.ct))
}

geo.logis.pen.2arm.ITE <- function(data){
  # covariates transformation
  x.dev.tx <- model.matrix(~ . - 1, data = data$data.dev.tx[,c(1:18)])
  x.dev.ct <- model.matrix(~ . - 1, data = data$data.dev.ct[,c(1:18)])
  x.dev <- model.matrix(~ . - 1, data = data$data.dev[,c(2:19)])
  x.val <- model.matrix(~ . - 1, data = data$data.val[,c(2:19)])
  y.dev.tx <- factor(data$data.dev.tx$OUTCOME6M, levels = c(0,1), labels = c(0,1))
  y.dev.ct <- factor(data$data.dev.ct$OUTCOME6M, levels = c(0,1), labels = c(0,1))
  
  
  # Train model
  alpha <- 0.9
  cv.lasso.tx <- cv.glmnet(x = x.dev.tx, y = y.dev.tx, alpha = alpha, type.measure = "auc", family = "binomial")
  cv.lasso.ct <- cv.glmnet(x = x.dev.ct, y = y.dev.ct, alpha = alpha, type.measure = "auc", family = "binomial")
  fit.dev.tx <- glmnet(x = x.dev.tx, y = y.dev.tx, alpha = alpha, family = "binomial",
                       lambda = cv.lasso.tx$lambda.min)
  fit.dev.ct <- glmnet(x = x.dev.ct, y = y.dev.ct, alpha = alpha, family = "binomial",
                       lambda = cv.lasso.ct$lambda.min)
  
  # Predict ITE on derivation sample
  y.dev.tx <- predict(fit.dev.tx, x.dev, type = "response")
  y.dev.ct <- predict(fit.dev.ct, x.dev, type = "response")
  pred.dev <- y.dev.tx - y.dev.ct
  
  # Predict ITE on validation sample
  y.val.tx <- predict(fit.dev.tx, x.val, type = "response")
  y.val.ct <- predict(fit.dev.ct, x.val, type = "response")
  pred.val <- y.val.tx - y.val.ct
  
  # generate data
  data.dev.rs <- data$data.dev %>% 
    mutate(ITE = pred.dev[,'s0'], 
           y.tx = y.dev.tx[,'s0'],
           y.ct = y.dev.ct[,'s0'],
           RS = ifelse(ITE < 0, "benefit", "harm")) %>%
    mutate(RS = as.factor(RS))
  
  data.val.rs <- data$data.val %>% 
    mutate(ITE = pred.val[,'s0'], 
           y.tx = y.val.tx[,'s0'],
           y.ct = y.val.ct[,'s0'],
           RS = ifelse(ITE < 0, "benefit", "harm")) %>%
    mutate(RS = as.factor(RS))
  
  return(list(data.dev.rs = data.dev.rs, data.val.rs = data.val.rs, 
              model.dev.tx = fit.dev.tx, model.dev.ct = fit.dev.ct))
}


logis.pen.global.ITE <- function(data){
  # data transformation
  formula <- as.formula(OUTCOME6M ~ RXASP:(.)+(.)-1)
  x.dev <- model.matrix(formula, data = data$data.dev)
  x.val <- model.matrix(formula, data = data$data.val)
  y.dev <- factor(data$data.dev$OUTCOME6M, levels = c(0,1), labels = c(0,1))
  
  # Train model
  cv.lasso <- cv.glmnet(x = x.dev, y = y.dev, alpha = 0.5, type.measure = "auc", family = "binomial")
  fit.dev <- glmnet(x = x.dev, y = y.dev, alpha = 0.5, family = "binomial",
                    lambda = cv.lasso$lambda.min)
  
  # Predict ITE on derivation sample
  pred.data.dev.tx <- data$data.dev %>% mutate(RXASP = "Y", RXASP = factor(RXASP, levels = c("N","Y"), labels = c("N","Y")))
  pred.data.dev.ct <- data$data.dev %>% mutate(RXASP = "N", RXASP = factor(RXASP, levels = c("N","Y"), labels = c("N","Y")))
  x.dev.tx <- model.matrix(formula, data = pred.data.dev.tx)
  x.dev.ct <- model.matrix(formula, data = pred.data.dev.ct)
  y.dev.tx <- predict(fit.dev, x.dev.tx, type = "response")
  y.dev.ct <- predict(fit.dev, x.dev.ct, type = "response")
  pred.dev <- y.dev.tx - y.dev.ct
  
  # Predict ITE on validation sample
  pred.data.val.tx <- data$data.val %>% mutate(RXASP = "Y", RXASP = factor(RXASP, levels = c("N","Y"), labels = c("N","Y")))
  pred.data.val.ct <- data$data.val %>% mutate(RXASP = "N", RXASP = factor(RXASP, levels = c("N","Y"), labels = c("N","Y")))
  x.val.tx <- model.matrix(formula, data = pred.data.val.tx)
  x.val.ct <- model.matrix(formula, data = pred.data.val.ct)
  y.val.tx <- predict(fit.dev, x.val.tx, type = "response")
  y.val.ct <- predict(fit.dev, x.val.ct, type = "response")
  pred.val <- y.val.tx - y.val.ct
  
  # generate data
  data.dev.rs <- data$data.dev %>% 
    mutate(ITE = pred.dev[,'s0'], 
           y.tx = y.dev.tx[,'s0'],
           y.ct = y.dev.ct[,'s0'],
           RS = ifelse(ITE < 0, "benefit", "harm")) %>%
    mutate(RS = as.factor(RS))
  
  data.val.rs <- data$data.val %>% 
    mutate(ITE = pred.val[,'s0'], 
           y.tx = y.val.tx[,'s0'],
           y.ct = y.val.ct[,'s0'],
           RS = ifelse(ITE < 0, "benefit", "harm")) %>%
    mutate(RS = as.factor(RS))
  
  return(list(data.dev.rs = data.dev.rs, data.val.rs = data.val.rs, 
              model.dev = fit.dev))
}

xgboost.global.ITE <- function(data){
  # data transformation
  formula <- as.formula(OUTCOME6M ~ RXASP:(.)+(.)-1)
  x.dev <- model.matrix(formula, data = data$data.dev)
  x.val <- model.matrix(formula, data = data$data.val)
  y.dev <- data$data.dev$OUTCOME6M
  
  # Train model
  fit.dev <- xgboost(
    data = x.dev,
    label = y.dev,
    max_depth = 8,
    eta = 0.3,
    nthread = 2,
    nrounds = 10,
    objective = "binary:logistic"
  )
  
  # Predict ITE on derivation sample
  pred.data.dev.tx <- data$data.dev %>% mutate(RXASP = "Y", RXASP = factor(RXASP, levels = c("N","Y"), labels = c("N","Y")))
  pred.data.dev.ct <- data$data.dev %>% mutate(RXASP = "N", RXASP = factor(RXASP, levels = c("N","Y"), labels = c("N","Y")))
  x.dev.tx <- model.matrix(formula, data = pred.data.dev.tx)
  x.dev.ct <- model.matrix(formula, data = pred.data.dev.ct)
  y.dev.tx <- predict(fit.dev, x.dev.tx)
  y.dev.ct <- predict(fit.dev, x.dev.ct)
  pred.dev <- y.dev.tx - y.dev.ct
  
  # Predict ITE on validation sample
  pred.data.val.tx <- data$data.val %>% mutate(RXASP = "Y", RXASP = factor(RXASP, levels = c("N","Y"), labels = c("N","Y")))
  pred.data.val.ct <- data$data.val %>% mutate(RXASP = "N", RXASP = factor(RXASP, levels = c("N","Y"), labels = c("N","Y")))
  x.val.tx <- model.matrix(formula, data = pred.data.val.tx)
  x.val.ct <- model.matrix(formula, data = pred.data.val.ct)
  y.val.tx <- predict(fit.dev, x.val.tx)
  y.val.ct <- predict(fit.dev, x.val.ct)
  pred.val <- y.val.tx - y.val.ct
  
  # generate data
  data.dev.rs <- data$data.dev %>% 
    mutate(ITE = pred.dev, 
           y.tx = y.dev.tx,
           y.ct = y.dev.ct,
           RS = ifelse(ITE < 0, "benefit", "harm")) %>%
    mutate(RS = as.factor(RS))
  
  data.val.rs <- data$data.val %>% 
    mutate(ITE = pred.val, 
           y.tx = y.val.tx,
           y.ct = y.val.ct,
           RS = ifelse(ITE < 0, "benefit", "harm")) %>%
    mutate(RS = as.factor(RS))
  
  return(list(data.dev.rs = data.dev.rs, data.val.rs = data.val.rs, 
              model.dev = fit.dev))
}

m4u.ITE <- function(data){
  # base model
  bmod <- glm(OUTCOME6M ~ RXASP, data = data$data.dev, family = binomial(link = "logit"))
  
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
    mutate(ITE = pred.dev[,"RXASPY"], RS = ifelse(ITE < 0, "benefit", "harm")) %>%
    mutate(RS = as.factor(RS))
  
  data.val.rs <- data$data.val %>%
    mutate(ITE = pred.val[,"RXASPY"], RS = ifelse(ITE < 0, "benefit", "harm")) %>%
    mutate(RS = as.factor(RS))
  
  
  return(list(data.dev.rs = data.dev.rs, data.val.rs = data.val.rs,
              model.dev = fit.dev, base.model = bmod))
  
}

geo.bart.global.ITE <- function(data){
  # covariates
  X.dm <- data$data.dev[,c(1:19)]
  
  # Train model
  fit.dev <- mc.gbart(x.train = model.matrix(~.-1, X.dm), 
                      y.train = data$data.dev$OUTCOME6M, 
                      type = "lbart", #'pbart' for probit BART or 'lbart' for logit BART
                      ntree = 100,
                      ndpost = 1000, 
                      mc.cores = 10, 
                      seed = 99)
  
  # Predict ITE on derivation sample
  X.dev.tx <- model.matrix(~.-1, X.dm %>% mutate(RXASP = "Y", RXASP = factor(RXASP, levels = c("N","Y"), labels = c("N","Y"))))
  X.dev.ct <- model.matrix(~.-1, X.dm %>% mutate(RXASP = "N", RXASP = factor(RXASP, levels = c("N","Y"), labels = c("N","Y"))))
  pred.y.dev.tx <- predict(fit.dev, X.dev.tx, mc.cores = 10)
  y.dev.tx <- pred.y.dev.tx$prob.test.mean
  pred.y.dev.ct <- predict(fit.dev, X.dev.ct, mc.cores = 10)
  y.dev.ct <- pred.y.dev.ct$prob.test.mean
  pred.dev <- y.dev.tx - y.dev.ct
  
  # Predict ITE on validation sample
  new.X.dm <- data$data.val[,c(1:19)]
  X.val.tx <- model.matrix(~.-1, new.X.dm %>% mutate(RXASP = "Y", RXASP = factor(RXASP, levels = c("N","Y"), labels = c("N","Y"))))
  X.val.ct <- model.matrix(~.-1, new.X.dm %>% mutate(RXASP = "N", RXASP = factor(RXASP, levels = c("N","Y"), labels = c("N","Y"))))
  pred.y.val.tx <- predict(fit.dev, X.val.tx, mc.cores = 10)
  y.val.tx <- pred.y.val.tx$prob.test.mean
  pred.y.val.ct <- predict(fit.dev, X.val.ct, mc.cores = 10)
  y.val.ct <- pred.y.val.ct$prob.test.mean
  pred.val <- y.val.tx - y.val.ct
  
  # generate data
  data.dev.rs <- data$data.dev %>% 
    mutate(ITE = pred.dev, 
           y.tx = y.dev.tx,
           y.ct = y.dev.ct,
           RS = ifelse(ITE < 0, "benefit", "harm")) %>%
    mutate(RS = as.factor(RS))
  
  data.val.rs <- data$data.val %>% 
    mutate(ITE = pred.val, 
           y.tx = y.val.tx,
           y.ct = y.val.ct,
           RS = ifelse(ITE < 0, "benefit", "harm")) %>%
    mutate(RS = as.factor(RS))
  
  return(list(data.dev.rs = data.dev.rs, data.val.rs = data.val.rs, 
              model.dev = fit.dev))
}


geo.bcf.ITE <- function(data){
  # covariates
  X.dm <- model.matrix(~ . - 1, data = data$data.dev[,c(2:19)]) # create all dummy variables without leading to multicollinearity
  
  # treatment
  W.num <- as.numeric(data$data.dev$RXASP)-1 # "N" -> 0, "Y" -> 1
  
  # Train model
  fit.dev <- bcf(y             = data$data.dev$OUTCOME6M,
                 z             = W.num,
                 x_control     = X.dm,
                 x_moderate    = X.dm,
                 pihat         = rep(0.5, nrow(data$data.dev)),
                 nburn         = 2000, # nburn should be much larger, at least a few thousand
                 nsim          = 2000,  # nsim should be much larger, at least a few thousand
                 save_tree_directory = here("tmp"),
                 log_file = here("tmp", sprintf("log_bcf_log_%s.txt", format(Sys.time(), "%Y%m%d_%H%M%S"))),
                 random_seed = 123,
                 n_threads = 10,
                 n_chains = 4)
  
  # Predict ITE on derivation sample
  pred.dev <- colMeans(fit.dev$tau)
  
  # Predict ITE on validation sample
  new.X.dm <- model.matrix(~ . - 1, data = data$data.val[,c(2:19)])
  new.W.num <- as.numeric(data$data.val$RXASP)-1 # "N" -> 0, "Y" -> 1
  pred.val.results <- predict(object = fit.dev,
                              x_predict_control = new.X.dm,
                              x_predict_moderate = new.X.dm,
                              pi_pred = rep(0.5, nrow(data$data.val)),
                              z_pred = new.W.num,
                              save_tree_directory = here("tmp"),
                              log_file = here("tmp", sprintf("log_bcf_log_%s.txt", format(Sys.time(), "%Y%m%d_%H%M%S"))),
                              n_cores = 1 #n_cores has to be 1, otherwise can not find the R script location
  )
  pred.val <- colMeans(pred.val.results$tau)
  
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


geo.xlearner.rf.ITE <- function(data){
  # Step 1: Estimate the response function for treatment and control group
  y.dev.tx <- ranger(OUTCOME6M ~ ., data = data$data.dev.tx, 
                     min.node.size = 1, min.bucket = 1, 
                     num.trees = 1000,
                     classification = T, keep.inbag = TRUE, 
                     num.threads = 6)
  y.dev.ct <- ranger(OUTCOME6M ~ ., data = data$data.dev.ct, 
                     min.node.size = 1, min.bucket = 1, 
                     num.trees = 1000,
                     classification = T, keep.inbag = TRUE, 
                     num.threads = 6)
  
  # Step 2: Impute the treatment effects for treatment and control group
  D.tx <- data$data.dev.tx$OUTCOME6M - predict(object = y.dev.ct, data = data$data.dev.tx[,c(1:18)])$predictions
  D.ct <- predict(object = y.dev.tx, data = data$data.dev.ct[,c(1:18)])$predictions - data$data.dev.ct$OUTCOME6M
  
  # Step 3: Estimate the treatment effect model
  tau_tx <- ranger(y = D.tx , x = data$data.dev.tx[,c(1:18)], 
                   min.node.size = 1, min.bucket = 1, 
                   num.trees = 1000,
                   classification = FALSE, keep.inbag = TRUE, 
                   num.threads = 6)
  tau_ct <- ranger(y = D.ct , x = data$data.dev.ct[,c(1:18)], 
                   min.node.size = 1, min.bucket = 1, 
                   num.trees = 1000,
                   classification = FALSE, keep.inbag = TRUE, 
                   num.threads = 6)
  
  # Step 4: Define the ITE estimate by propensity score
  ps_model <- glm(RXASP ~ ., data = data$data.dev[,c(1:19)], family = binomial(link = "logit"))
  score.dev <- predict(ps_model, newdata = data$data.dev[,c(2:19)], type = "response")
  pred.dev <- (1-score.dev) * predict(object = tau_tx, data = data$data.dev[,c(2:19)])$predictions + 
    score.dev * predict(object = tau_ct, data = data$data.dev[,c(2:19)])$predictions
  
  score.val <- predict(ps_model, newdata = data$data.val[,c(2:19)], type = "response")
  pred.val <- (1-score.val) * predict(object = tau_tx, data = data$data.val[,c(2:19)])$predictions + 
    score.val * predict(object = tau_ct, data = data$data.val[,c(2:19)])$predictions
  
  # generate data
  data.dev.rs <- data$data.dev %>% 
    mutate(ITE = pred.dev, 
           RS = ifelse(ITE < 0, "benefit", "harm")) %>%
    mutate(RS = as.factor(RS))
  
  data.val.rs <- data$data.val %>% 
    mutate(ITE = pred.val, 
           RS = ifelse(ITE < 0, "benefit", "harm")) %>%
    mutate(RS = as.factor(RS))
  
  return(list(data.dev.rs = data.dev.rs, data.val.rs = data.val.rs, 
              model.dev.tx = tau_tx, model.dev.ct = tau_ct))
}


geo.xlearner.bart.ITE <- function(data){
  data.dev.tx <- model.matrix(~.-1, data$data.dev.tx[,c(1:18)])
  data.dev.ct <- model.matrix(~.-1, data$data.dev.ct[,c(1:18)])
  data.dev <- model.matrix(~.-1, data$data.dev[,c(2:19)])
  data.val <- model.matrix(~.-1, data$data.val[,c(2:19)])
  
  # Step 1: Estimate the response function for treatment and control group
  y.dev.tx <- mc.gbart(x.train = data.dev.tx, 
                       y.train = data$data.dev.tx$OUTCOME6M, 
                       type = "pbart", #'pbart' for probit BART or 'lbart' for logit BART
                       ntree = 100,
                       ndpost = 1000, 
                       mc.cores = 10, 
                       seed = 99)
  y.dev.ct <- mc.gbart(x.train = data.dev.ct, 
                       y.train = data$data.dev.ct$OUTCOME6M, 
                       type = "pbart", #'pbart' for probit BART or 'lbart' for logit BART
                       ntree = 100,
                       ndpost = 1000, 
                       mc.cores = 10, 
                       seed = 99)
  
  # Step 2: Impute the treatment effects for treatment and control group
  pred.tx <- predict(y.dev.ct, data.dev.tx, mc.cores = 10)
  pred.ct <- predict(y.dev.tx, data.dev.ct, mc.cores = 10)
  D.tx <- data$data.dev.tx$OUTCOME6M - pred.tx$prob.test.mean
  D.ct <- pred.ct$prob.test.mean - data$data.dev.ct$OUTCOME6M
  
  # Step 3: Estimate the treatment effect model
  tau_tx <- mc.gbart(x.train = data.dev.tx, 
                     y.train = D.tx, 
                     type = "wbart", #'wbart' is for weighted BART
                     ntree = 100,
                     ndpost = 1000, 
                     mc.cores = 10, 
                     seed = 99)
  tau_ct <- mc.gbart(x.train = data.dev.ct, 
                     y.train = D.ct, 
                     type = "wbart", 
                     ntree = 100,
                     ndpost = 1000, 
                     mc.cores = 10, 
                     seed = 99)
  
  # Step 4: Define the ITE estimate by propensity score
  ps_model <- glm(RXASP ~ ., data = data$data.dev[,c(1:19)], family = binomial(link = "logit"))
  score.dev <- predict(ps_model, newdata = data$data.dev[,c(2:19)], type = "response")
  pred.tau.1.dev <- predict(tau_tx, data.dev)
  pred.tau.0.dev <- predict(tau_ct, data.dev)
  pred.dev <- (1-score.dev) * apply(pred.tau.1.dev,2, mean) + 
    score.dev * apply(pred.tau.0.dev,2, mean)
  
  score.val <- predict(ps_model, newdata = data$data.val[,c(2:19)], type = "response")
  pred.tau.1.val <- predict(tau_tx, data.val)
  pred.tau.0.val <- predict(tau_ct, data.val)
  pred.val <- (1-score.val) * apply(pred.tau.1.val,2, mean) + 
    score.val * apply(pred.tau.0.val,2, mean)
  
  # generate data
  data.dev.rs <- data$data.dev %>% 
    mutate(ITE = pred.dev, 
           RS = ifelse(ITE < 0, "benefit", "harm")) %>%
    mutate(RS = as.factor(RS))
  
  data.val.rs <- data$data.val %>% 
    mutate(ITE = pred.val, 
           RS = ifelse(ITE < 0, "benefit", "harm")) %>%
    mutate(RS = as.factor(RS))
  
  return(list(data.dev.rs = data.dev.rs, data.val.rs = data.val.rs, 
              model.dev.tx = tau_tx, model.dev.ct = tau_ct))
}


geo.drlearner.rf.ITE <- function(data){
  data.dev.1 <- sample_frac(data$data.dev, 0.5, replace = FALSE)
  data.dev.2 <- anti_join(data$data.dev, data.dev.1) %>% suppressMessages()
  data.dev.1.tx <- data.dev.1 %>% dplyr::filter(RXASP == "Y") %>% dplyr::select(-RXASP)
  data.dev.1.ct <- data.dev.1 %>% dplyr::filter(RXASP == "N") %>% dplyr::select(-RXASP)
  
  # Step 1: Nuisance training
  # Estimate the propensity score
  ps_model <- glm(RXASP ~ ., data = data.dev.1[,c(1:19)], family = binomial(link = "logit"))
  
  # Estimate the outcome for treatment and control group
  y.dev.1.tx <- ranger(OUTCOME6M ~ ., data = data.dev.1.tx, 
                       min.node.size = 1, min.bucket = 1, 
                       num.trees = 1000,
                       classification = F, keep.inbag = TRUE, 
                       num.threads = 6)
  y.dev.1.ct <- ranger(OUTCOME6M ~ ., data = data.dev.1.ct, 
                       min.node.size = 1, min.bucket = 1, 
                       num.trees = 1000,
                       classification = F, keep.inbag = TRUE, 
                       num.threads = 6)
  
  # Step 2: Pseudo-outcome regression
  score.dev.2 <- predict(ps_model, newdata = data.dev.2[,c(2:19)], type = "response")
  epsilon <- .01
  score.dev.2 <- ifelse(score.dev.2 < epsilon, epsilon, ifelse(score.dev.2 > 1 - epsilon, 1 - epsilon, score.dev.2))
  
  y1.hat.dev.2 <- predict(y.dev.1.tx, data.dev.2[,c(2:19)])$predictions
  y0.hat.dev.2 <- predict(y.dev.1.ct, data.dev.2[,c(2:19)])$predictions
  
  tr.dev.2 <- ifelse(data.dev.2$RXASP == "Y", 1, 0)
  pseudo_outcome <- y1.hat.dev.2 - y0.hat.dev.2 + 
    1/score.dev.2 * (tr.dev.2 * (data.dev.2$OUTCOME6M - y1.hat.dev.2)) -
    1/(1 - score.dev.2) * ((1 - tr.dev.2) * (data.dev.2$OUTCOME6M - y0.hat.dev.2))
  
  tau_dr_model <- ranger(y = pseudo_outcome, x = data.dev.2[, c(2:19)], 
                         min.node.size = 1, min.bucket = 1, 
                         keep.inbag = TRUE,
                         num.trees = 1000, num.threads = 6)
  
  # Step 3: Compute the ITE
  pred.dev <- predict(tau_dr_model, data$data.dev[,c(2:19)])$predictions
  pred.val <- predict(tau_dr_model, data$data.val[,c(2:19)])$predictions
  
  # generate data
  data.dev.rs <- data$data.dev %>% 
    mutate(ITE = pred.dev, 
           RS = ifelse(ITE < 0, "benefit", "harm")) %>%
    mutate(RS = as.factor(RS))
  
  data.val.rs <- data$data.val %>% 
    mutate(ITE = pred.val, 
           RS = ifelse(ITE < 0, "benefit", "harm")) %>%
    mutate(RS = as.factor(RS))
  
  return(list(data.dev.rs = data.dev.rs, data.val.rs = data.val.rs, 
              model.dev = tau_dr_model))
}


## ---- Calculate mbcb -----
calculate_mbcb <- function(data) {
  
  p_tx <- data$y.tx
  p_ct <- data$y.ct
  ite  <- data$ITE
  n <- nrow(data)
  numerator   <- 0
  denominator <- 0
  
  for (k in 1:n) {
    for (l in 1:n) {
      if (k == l) next  # skip identical pairs
      
      # Pattern components (naming follows paper)
      pb1 <- (1 - p_tx[k]) * p_ct[k] * (1 - p_tx[l]) * (1 - p_ct[l])
      pb2 <- (1 - p_tx[k]) * p_ct[k] *      p_tx[l]  *      p_ct[l]
      pb3 <- (1 - p_tx[k]) * p_ct[k] *      p_tx[l]  * (1 - p_ct[l])
      pb4 <- (1 - p_tx[k]) * (1 - p_ct[k]) * p_tx[l] * (1 - p_ct[l])
      pb5 <-      p_tx[k]  *      p_ct[k]  * p_tx[l] * (1 - p_ct[l])
      
      P_benefit_kl <- pb1 + pb2 + pb3 + pb4 + pb5
      
      # Determine weight
      if (ite[k] < ite[l]) {
        w <- 1
      } else if (ite[k] == ite[l]) {
        w <- 0.5
      } else {
        w <- 0
      }
      
      numerator   <- numerator   + w * P_benefit_kl
      denominator <- denominator + P_benefit_kl
    }
  }
  mbcb <- numerator / denominator
  return(mbcb)
}


## ---- Calculate ATE -----
calc.ATE <- function(data){
  data <- as.data.frame(data)
  model <- glm(OUTCOME6M ~ RXASP, data = data, family = binomial(link = "logit"))
  ATE1 <- predict(model, newdata = data.frame(RXASP = "Y"), type = "response") - predict(model, newdata = data.frame(RXASP = "N"), type = "response")
  ATE2 <- mean(data$OUTCOME6M[data$RXASP == "Y"], na.rm = T) -
    mean(data$OUTCOME6M[data$RXASP == "N"], na.rm = T)
  
  return(data.frame(ATE1 = ATE1, ATE2 = ATE2))
}

calc.ATE.Odds <- function(data, log.odds = T){
  data <- as.data.frame(data)
  model <- glm(OUTCOME6M ~ RXASP, data = data, family = binomial(link = "logit"))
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
                    n.tr = sum(data$RXASP == "Y"), n.ct = sum(data$RXASP == "N")))
}

calc.ATE.RR <- function(data){
  data <- as.data.frame(data)
  model <- glm(OUTCOME6M ~ RXASP, data = data, family = quasipoisson(link = "log"))
  ATE.odds <- exp(coef(model)[2])
  ATE.lb <- exp(suppressMessages(confint(model)[2,1]))
  ATE.ub <- exp(suppressMessages(confint(model)[2,2]))
  return(data.frame(ATE.odds = ATE.odds, ATE.lb = ATE.lb, ATE.ub = ATE.ub, 
                    n.total = nrow(data), 
                    n.tr = sum(data$RXASP == "Y"), n.ct = sum(data$RXASP == "N")))
}


## ---- Calculate Calibration-based Pseudo R-squared -----
pseudoR2 <- function(data, n_quantiles) {
  # Cut population into K subgroups based on predicted ITE
  quantile_thresholds <- quantile(data$ITE, probs = seq(0, 1, length.out = n_quantiles + 1), na.rm = TRUE)
  grouped_results <- data %>%
    mutate(
      ITE_Group = cut(ITE, breaks = quantile_thresholds, include.lowest = TRUE)
    ) %>%
    group_by(ITE_Group) %>%
    group_modify(~ {
      .x %>%
        summarise(
          group_ATE = mean(if_else(RXASP == "Y", OUTCOME6M, NA_real_), na.rm = TRUE) -
            mean(if_else(RXASP == "N", OUTCOME6M, NA_real_), na.rm = TRUE),
          group_mean_ITE = mean(ITE, na.rm = TRUE),
          n = n()
        )
    }) %>% 
    ungroup()
  
  # Overall ATE calculation (baseline model)
  overall_ATE <- mean(data$OUTCOME6M[data$RXASP == "Y"], na.rm = TRUE) -
    mean(data$OUTCOME6M[data$RXASP == "N"], na.rm = TRUE)
  
  # Calibration scores
  cal_score_model <- sum(
    grouped_results$n / nrow(data) *
      abs(grouped_results$group_mean_ITE - grouped_results$group_ATE)
  )
  cal_score_baseline <- sum(
    grouped_results$n / nrow(data) *
      abs(overall_ATE - grouped_results$group_ATE)
  )
  R_C_squared <- 1 - (cal_score_model / cal_score_baseline)
  
  return(R_C_squared)
}

## ---- Benefit-Harm Group Study ------

logis_model_bh <- function(data, group="", sample="") {
  # Filter data for the specified group
  group_data <- data %>% dplyr::filter(RS == group)
  
  # Fit logistic regression model
  model <- glm(OUTCOME6M ~ RXASP, data = group_data, family = binomial(link = "logit"))
  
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


bh_repeat_exp <-  function(split = 2/3, n=1000, model = "logistic", model.data=data){
  bh.est <- data.frame()
  pbar <- progress_bar$new(format = "(:spin) [:bar] :percent [Elapsed time: :elapsedfull || Estimated time remaining: :eta]",
                           total = n,
                           complete = "=",   # Completion bar character
                           incomplete = "-", # Incomplete bar character
                           current = ">",    # Current bar character
                           clear = FALSE,    # If TRUE, clears the bar when finish
                           width = 100)
  for (i in 1:n){
    splitted.data <- split_data(model.data, split)
    compl.data <- remove_NA_data(splitted.data)
    if (model == "logistic"){
      results <- logis.ITE(compl.data)}
    else if (model == "random forest"){
      results <- rf.ITE(compl.data)}
    else if (model == "svm"){
      results <- svm.ITE(compl.data)}
    else if (model == "causal forest"){
      results <- cf.ITE(compl.data)}
    else if (model == "logistic penal 2 arm"){
      results <- logis.pen.2arm.ITE(compl.data)}
    else if (model == "logistic penal global"){
      results <- logis.pen.global.ITE(compl.data)}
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


geo_bh_repeat_exp <-  function(Region="Europe", model.list = c("logistic", "random forest"),model_data=data ){
  ATE.est <- data.frame()
  pbar <- progress_bar$new(format = "(:spin) [:bar] :percent [Elapsed time: :elapsedfull || Estimated time remaining: :eta]",
                           total = length(model.list),
                           complete = "=",   # Completion bar character
                           incomplete = "-", # Incomplete bar character
                           current = ">",    # Current bar character
                           clear = FALSE,    # If TRUE, clears the bar when finish
                           width = 100)
  for (i in 1:length(model.list)){
    model <- model.list[i]
    print(model)
    splitted.data <- geo_split_data(model_data, region = Region)
    compl.data <- remove_NA_data(splitted.data)
    if (model == "logistic"){
      results <- geo_logis.ITE(compl.data)}
    else if (model == "random forest"){
      results <- rf.ITE(compl.data)}
    else if (model == "support_vector_machine"){
      results <- svm.ITE(compl.data)}
    else if (model == "xgboost_2_arm"){
      results <- geo.xgboost.ITE(compl.data)}
    else if (model == "penalized_logistic_regression_2_arm"){
      results <- geo.logis.pen.2arm.ITE(compl.data)}
    else if (model == "global_logistic_regression"){
      results <- geo.logis.global.te.ITE(compl.data)}
    else if (model == "penalized_logistic_regression_global"){
      results <- logis.pen.global.ITE(compl.data)}
    else if (model == "xgboost_global"){
      results <- xgboost.global.ITE(compl.data)}
    else if (model == "bart_global"){
      results <- geo.bart.global.ITE(compl.data)}
    else if (model == "Xlearner_RF"){
      results <- geo.xlearner.rf.ITE(compl.data)}
    else if (model == "Xlearner_BART"){
      results <- geo.xlearner.bart.ITE(compl.data)}
    else if (model == "DRlearner_RF"){
      results <- geo.drlearner.rf.ITE(compl.data)}
    else if (model == "causal_forest"){
      results <- geo.cf.ITE(compl.data)}
    else if (model == "bayesian_causal_forest"){
      results <- geo.bcf.ITE(compl.data)}
    else if (model == "model4you"){
      results <- m4u.ITE(compl.data)}
    else {
      stop("Invalid model")
    }
    ATE.dev.be <- mean(results[["data.dev.rs"]] %>% dplyr::filter(RS == "benefit") %>% dplyr::filter(RXASP == "Y") %>% pull(OUTCOME6M), na.rm = T) - mean(results[["data.dev.rs"]] %>% dplyr::filter(RS == "benefit") %>% dplyr::filter(RXASP == "N") %>% pull(OUTCOME6M), na.rm = T)
    ATE.dev.ha <- mean(results[["data.dev.rs"]] %>% dplyr::filter(RS == "harm") %>% dplyr::filter(RXASP == "Y") %>% pull(OUTCOME6M), na.rm = T) - mean(results[["data.dev.rs"]] %>% dplyr::filter(RS == "harm") %>% dplyr::filter(RXASP == "N") %>% pull(OUTCOME6M), na.rm = T)
    ATE.val.be <- mean(results[["data.val.rs"]] %>% dplyr::filter(RS == "benefit") %>% dplyr::filter(RXASP == "Y") %>% pull(OUTCOME6M), na.rm = T) - mean(results[["data.val.rs"]] %>% dplyr::filter(RS == "benefit") %>% dplyr::filter(RXASP == "N") %>% pull(OUTCOME6M), na.rm = T)
    ATE.val.ha <- mean(results[["data.val.rs"]] %>% dplyr::filter(RS == "harm") %>% dplyr::filter(RXASP == "Y") %>% pull(OUTCOME6M), na.rm = T) - mean(results[["data.val.rs"]] %>% dplyr::filter(RS == "harm") %>% dplyr::filter(RXASP == "N") %>% pull(OUTCOME6M), na.rm = T)
    
    ATE.est <- rbind(ATE.est, 
                     data.frame(ATE = ATE.dev.be, RS = "benefit", sample = "derivation"),
                     data.frame(ATE = ATE.dev.ha, RS = "harm", sample = "derivation"),
                     data.frame(ATE = ATE.val.be, RS = "benefit", sample = "validation"),
                     data.frame(ATE = ATE.val.ha, RS = "harm", sample = "validation"),
                     make.row.names=F)
    pbar$tick()
    Sys.sleep(0.01)
  }
  
  ATE.est <- ATE.est %>% mutate(RS = as.factor(RS), sample = as.factor(sample))
  return(ATE.est)
}


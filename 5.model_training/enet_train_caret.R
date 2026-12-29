library(glmnet)
library(recipes)
library(caret)

# Collect times in a summary table
enet_train_caret_times <- data.frame(
  dataset = character(),
  time_taken_sec = numeric()
)

## Caret Machine Learning
enet_train_caret <- sapply(ls(pattern = "^train2"), function(x){
  ## Set seed for reproducibility
  set.seed(seed_models)
  
  enet_param <- model_params_caret_all[["enet"]]
  alpha <- enet_param[["alpha"]]
  lambda <- enet_param[["lambda"]]
  enet_tunegrid <- expand.grid(
    alpha = seq(alpha[1], alpha[2], length.out=alpha[3])
    , lambda = exp(seq(lambda[1], lambda[2], length.out=lambda[3]))
  )
  
  nn <- x
  df <- get(x)
  
  start <- Sys.time()
	out <- caret::train(model_recipe_caret[[nn]]
		, data = df
		, method = "glmnet"
		, metric = performance_metric_caret
		, family = "binomial"
		, tuneGrid = enet_tunegrid
		, trControl = model_control_caret
	)
	
	end <- Sys.time()
	
	# append runtime info outside the function to an object in global environment
	enet_train_caret_times <<- rbind(enet_train_caret_times, data.frame(
	  dataset = nn,
	  time_taken_sec = as.numeric(end - start, units = "secs")
	))
	
	return(out)	
}, simplify=FALSE)


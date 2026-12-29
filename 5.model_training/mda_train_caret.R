library(mda)
library(recipes)
library(caret)

# Collect times in a summary table
mda_train_caret_times <- data.frame(
  dataset = character(),
  time_taken_sec = numeric()
)

## Caret Machine Learning
mda_train_caret <- sapply(ls(pattern = "^train2"), function(x){
  ## Set seed for reproducibility
  set.seed(seed_models)
  
  mda_param <- model_params_caret_all[["mda"]]
  nprune <- mda_param[["nprune"]]
  degree <- mda_param[["degree"]]
  subclasses <- mda_param[["subclasses"]]
  K <- mda_param[["K"]]
  model <- mda_param[["model"]]
  NumVars <- mda_param[["NumVars"]]
  lambda <- mda_param[["lambda"]]
  R <- mda_param[["R"]]
  
  mda_tunegrid <- expand.grid(
    subclasses = subclasses
    #nprune = floor(seq(nprune[1], nprune[2], length.out=nprune[3])) 
    #, degree = degree
    #, K = K
    #, model = model
    #, NumVars = NumVars
    #, lambda = exp(seq(lambda[1], lambda[2], length.out=lambda[3])) 
    #, R = R
  )
  
  nn <- x
  x <- get(x)
  
  start <- Sys.time()
	out <- caret::train(model_recipe_caret[[nn]]
		, data = x
		, method = "mda" #rmda, amdai, smda, bagFDA, fda
		, metric = performance_metric_caret
		, tuneGrid = mda_tunegrid
		, trControl = model_control_caret
	)
	
	end <- Sys.time()
	
	# append runtime info outside the function to an object in global environment
	mda_train_caret_times <<- rbind(mda_train_caret_times, data.frame(
	  dataset = nn,
	  time_taken_sec = as.numeric(end - start, units = "secs")
	))
	
	return(out)	
}, simplify=FALSE)


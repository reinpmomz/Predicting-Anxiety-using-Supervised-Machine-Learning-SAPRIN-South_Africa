library(pls)
library(recipes)
library(caret)

# Collect times in a summary table
pls_train_caret_times <- data.frame(
  dataset = character(),
  time_taken_sec = numeric()
)

## Caret Machine Learning
pls_train_caret <- sapply(ls(pattern = "^train2"), function(x){
  ## Set seed for reproducibility
  set.seed(seed_models)
  
  pls_param <- model_params_caret_all[["pls"]]
  ncomp <- pls_param[["ncomp"]]
  pls_tunegrid <- expand.grid(
    ncomp = floor(seq(ncomp[1], ncomp[2], length.out=ncomp[3]))
  )
  
  nn <- x
  x <- get(x)
  
  start <- Sys.time()
	out <- caret::train(model_recipe_caret[[nn]]
		, data = x
		, method = "pls" #kernelpls, pls, simpls, widekernelpls
		, metric = performance_metric_caret
		, tuneGrid = pls_tunegrid
		, trControl = model_control_caret
	)
	
	end <- Sys.time()
	
	# append runtime info outside the function to an object in global environment
	pls_train_caret_times <<- rbind(pls_train_caret_times, data.frame(
	  dataset = nn,
	  time_taken_sec = as.numeric(end - start, units = "secs")
	))
	
	return(out)	
}, simplify=FALSE)


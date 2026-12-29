library(class)
library(recipes)
library(caret)

# Collect times in a summary table
knn_train_caret_times <- data.frame(
  dataset = character(),
  time_taken_sec = numeric()
)

## Caret Machine Learning
knn_train_caret <- sapply(ls(pattern = "^train2"), function(x){
  ## Set seed for reproducibility
  set.seed(seed_models)
  
  knn_param <- model_params_caret_all[["knn"]]
  k <- knn_param[["k"]]
  
  knn_tunegrid <- expand.grid(
    k = floor(seq(k[1], k[2], length.out=k[3])) 
  )
  
  nn <- x
  x <- get(x)
  
  start <- Sys.time()
	out <- caret::train(model_recipe_caret[[nn]]
		, data = x
		, method = "knn"
		, metric = performance_metric_caret
		, tuneGrid = knn_tunegrid
		, trControl = model_control_caret
	)
	
	end <- Sys.time()
	
	# append runtime info outside the function to an object in global environment
	knn_train_caret_times <<- rbind(knn_train_caret_times, data.frame(
	  dataset = nn,
	  time_taken_sec = as.numeric(end - start, units = "secs")
	))
	
	return(out)	
}, simplify=FALSE)


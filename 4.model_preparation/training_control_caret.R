library(dplyr)
library(caret)

model_control_caret <- caret::trainControl(method = "adaptive_cv"
                                        	, number = nfolds
                                        	, adaptive = list(min = 5
                                        	                  , alpha = 0.05
                                        	                  , method = "gls"
                                        	                  , complete = TRUE
                                        	                  )
                                        	, search = "grid"
                                        	, classProbs = TRUE
                                        	, returnData = FALSE
                                        	, summaryFunction = twoClassSummary
                                        	, seeds = NULL
                                        	, allowParallel = TRUE
                                        	)
  


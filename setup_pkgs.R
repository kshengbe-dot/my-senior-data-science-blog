pkgs <- c("tidyverse","janitor","knitr","scales","viridis","sf","leaflet","tidymodels","glmnet","ranger","xgboost"); miss <- pkgs[!pkgs %in% installed.packages()[,"Package"]]; if(length(miss)) install.packages(miss, repos="https://cloud.r-project.org"); cat("All requested R packages ready.
")

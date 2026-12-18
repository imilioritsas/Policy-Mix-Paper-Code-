# =========================================================
#   Model Specification & Policy Effects Calculations 
# =========================================================

set.seed(1230) 

ltitle1="Results_WindDrivers_Analysis_robustness_check_EU27_UK.txt"

# Prepare Data

data_test <- read.csv("WinddepDrivers_dataset.csv")
data_test <- as.data.table(data_test)

#correlation matrix
#useful to assess the dependent - independent variables relationships
correlation_matrix<-c(cor(data_test$lwind.additions, data_test$lltir, use="complete.obs"),
                      cor(data_test$lwind.additions, data_test$lwind.costs, use = "complete.obs"))
print(correlation_matrix)


#Analysis:
#wind 

cat(
  paste0(
    "#################################################################### \n",
    "#                                                                  # \n",
    "#                 Wind deployment DRIVERS Europe - ANALYSIS                        # \n",
    "#                                                                  # \n",
    "#################################################################### \n",
    "\n \n \n"),
  file = ltitle1
)

# Analysis


cat(
  paste0(
    "#################################################################### \n",
    "#                                                                  # \n",
    "#                 Wind DRIVERS Europe - ANALYSIS                     # \n",
    "#                                                                  # \n",
    "#################################################################### \n",
    "\n \n \n"),
  file = ltitle1
)

sample<-Europe_iso 
dat_test <- filter(data_test, country %in% sample, year>=1990) 


# Print Sample Header
cat(
  paste0(
    "############################## \n",
    "#  SAMPLE = ", length(sample), " \n",
    "############################## \n",
    "\n \n "),
  file = ltitle1,
  append = T
)

for(p.value in c(.05, .02, .01)){
  
  # Break analysis:
  is <- isatpanel(
    data = dat_test,
    formula = "lwind.additions ~ lltir  + lwind.costs", 
    index = c("country", "year"),
    effect = "individual",
    iis = T,
    tis = T,
    fesis = T, 
    t.pval=p.value,
    plot= T
  )
  
  # Print analysis results
  cat(
    paste0(
      " \n ###########################", 
      " \n # p-value: ", p.value,
      " \n \n "), 
    file = ltitle1, 
    append = T)
  
  sink(ltitle1, append=T)
  print(is)
  sink()
  
  cat(" \n \n \n \n \n", 
      file = ltitle1, 
      append = T)
}




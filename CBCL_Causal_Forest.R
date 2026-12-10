## be sure to set the working directory before importing data
#CBCL_data=readRDS("~/BCHCP/Datasets/CBCL_data.RDS")

CBCL_data = readRDS("CBCL_synthetic_data.RDS") 

 
 
## to use the CDI data, simply replace CBCL_data with CDI_data
## we use the ifelse() command to create dummy variables 
## for each level of categorical predictors        

## For education
 CBCL_data$Education_elementary=ifelse(CBCL_data$Education=="Elementary",1,0)
 CBCL_data$Education_highschool=ifelse(CBCL_data$Education=="High School",1,0)
 CBCL_data$Education_postsecondary=ifelse(CBCL_data$Education=="Post-Secondary",1,0)
## For ethnic background
 CBCL_data$Ethnicity_white=ifelse(CBCL_data$Ethnicity=="White",1,0)
 CBCL_data$Ethnicity_indigenous = ifelse(CBCL_data$Ethnicity=="Indigenous",1,0)
 CBCL_data$Ethnicity_mixed = ifelse(CBCL_data$Ethnicity=="Mixed",1,0)
 CBCL_data$Ethnicity_asian = ifelse(CBCL_data$Ethnicity=="Asian",1,0)
 CBCL_data$Ethnicity_other = ifelse(CBCL_data$Ethnicity=="Other",1,0)
 
 
# install.packages("grf") ## install grf if needed
library(grf) ## load package to fit the causal forest
set.seed(123) ## set seed for reproducibility
## list of covariates to use in the causal forests
covariate_names=c("Age","Income","SingleParent","EnglishFirst","UnstableHousing",
              "Distress","ChildMaltreatment","IPV", "Education_elementary","Education_highschool",
              "Education_postsecondary","Ethnicity_white","Ethnicity_indigenous","Ethnicity_mixed",
              "Ethnicity_asian","Ethnicity_other")
## X is the dataframe with covariates, Y is the vector of response values
## W is the vector of binary (0/1) treatment indicators
## W.hat is the propensity score of treatment received. 
## To tune all hyperparameters via cross-validation, replace "none" with "all"
## To see default h@yperparameter values, use the ?causal_forest command
CBCL_crf = causal_forest(X=CBCL_data[,covariate_names],
            Y=CBCL_data$external_tscore, W=CBCL_data$TreatGroup,num.trees = 4000, W.hat = 0.5,
            tune.parameters="none")
  
varimp=variable_importance(CBCL_crf)
rownames(varimp)=names(CBCL_data[,covariate_names])
print(varimp)

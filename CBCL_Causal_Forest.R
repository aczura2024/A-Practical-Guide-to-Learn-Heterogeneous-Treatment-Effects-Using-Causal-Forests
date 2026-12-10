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


#                                 [,1]
# Age                     0.2032085290
# Income                  0.2904590185
# SingleParent            0.0257003869
# EnglishFirst            0.0068892753
# UnstableHousing         0.0451876938
# Distress                0.2369490453
# ChildMaltreatment       0.0351774265
# IPV                     0.0332595850
# Education_elementary    0.0304947909
# Education_highschool    0.0235540887
# Education_postsecondary 0.0127986432
# Ethnicity_white         0.0276070791
# Ethnicity_indigenous    0.0174029846
# Ethnicity_mixed         0.0105854710
# Ethnicity_asian         0.0005503726
# Ethnicity_other         0.0001756098

plot(get_tree(CBCL_crf,3)) ##this reproduces Figure 2
CATEs=predict(CBCL_crf,estimate.variance = T)
CBCL_data$tau_hat=CATEs$predictions
head(round(CBCL_data$tau_hat,2))

# [1] -1.24 -3.68 -2.64 -2.56 -3.73 -2.90

CBCL_data$var_tau=CATEs$variance.estimates
head(round(CBCL_data$var_tau,2))

# [1] 4.88 3.64 2.91 2.04 2.44 1.52
   
# Print the average treatment effect
ATE=average_treatment_effect(CBCL_crf,target.sample = "all")
print(round(ATE,2))

# > print(round(ATE,2))
# estimate  std.err 
#  -2.25     0.73 

# Print a 95% confidence interval for the ATE
cat(round(ATE[1]-1.96*ATE[2],2),round(ATE[1]+1.96*ATE[2],2))
# -3.69 -0.82


library(ggplot2) ##use this library for plotting
ggplot(data=CBCL_data,aes(x=tau_hat)) +
  geom_histogram(fill="cyan") +
  geom_vline(xintercept = ATE[1],color="red") +
  labs(title=expression(bold("Behaviour: CBCL")),
       x=expression(paste(hat(tau)(X))), y="Count") +
  theme_minimal() +
  ## can adjust x and y coordinates for ATE values if they overlap the bars
  geom_text(label=paste0("ATE = ",round(ATE[1],2), "\n(SE = ", round(ATE[2],2), ")"), 
            x = -5, y = 45,size=6) + theme(plot.title = element_text(hjust = 0.5,size=18),
                                           axis.text = element_text(size = 14,face="bold"),
                                           axis.title = element_text(size=16))

# The output will be CATE Histogram.png


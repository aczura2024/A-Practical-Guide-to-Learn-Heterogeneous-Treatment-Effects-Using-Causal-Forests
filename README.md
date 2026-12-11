This project supplements the paper A Practical Guide to Learn Heterogeneous Treatment Effects Using Causal Forests. The code files are divided into 2 parts. 

1. First, please run the file "Causal Forest Code Part 1.R" and download "CBCL_synthetic_data.RDS". This file imports the synthetic dataset and defines some additional variables. It then fits a causal forest model
   and illustrates some key outputs, including the variable importance measures, average treatment effect and a plot of the distribution of the CATE values.

2. Second, please run the file "Causal Forest Code Part 2.R" and download "CBCL_imputed_synthetic_data.RDS". Make sure you have the tau_hat variable from the first script, as this is needed for the regression analysis. This code fits a generalized additive model with 2 spline terms and 9 linear terms. This allows us to gauge how the CATE values vary across different covariate values. The associated regression summary output and a plot of the spline terms are shown. Readers are encouraged to examine the visual relationship between the CATEs and numeric variables in their own data. If scatterplots show a linear trend, it is recommended to use the lm() function in R to use ordinary linear regression. 

The attached file "Causal Forest Workflow.html" illustrates the steps in a single document, readers may view this if they wish. Alternatively, the code workflow is displayed below. 

# Causal Forest Code Part 1.R Begins Here

```{r}
# be sure to set the working directory before importing data
# CBCL_data=readRDS("~/BCHCP/Datasets/CBCL_data.RDS")

CBCL_data = readRDS("CBCL_synthetic_data.RDS") 

 
 
# to use the CDI data, simply replace CBCL_data with CDI_data
# we use the ifelse() command to create dummy variables 
# for each level of categorical predictors        

# For education
CBCL_data$Education_elementary=ifelse(CBCL_data$Education=="Elementary",1,0)
CBCL_data$Education_highschool=ifelse(CBCL_data$Education=="High School",1,0)
CBCL_data$Education_postsecondary=ifelse(CBCL_data$Education=="Post-Secondary",1,0)

## For ethnic background
CBCL_data$Ethnicity_white=ifelse(CBCL_data$Ethnicity=="White",1,0)
CBCL_data$Ethnicity_indigenous = ifelse(CBCL_data$Ethnicity=="Indigenous",1,0)
CBCL_data$Ethnicity_mixed = ifelse(CBCL_data$Ethnicity=="Mixed",1,0)
CBCL_data$Ethnicity_asian = ifelse(CBCL_data$Ethnicity=="Asian",1,0)
CBCL_data$Ethnicity_other = ifelse(CBCL_data$Ethnicity=="Other",1,0)
 
# install grf if needed
# install.packages("grf") 
 
# load package to fit the causal forest
suppressMessages(suppressWarnings(library(grf)))
  
set.seed(123) ## set seed for reproducibility
# list of covariates to use in the causal forests
covariate_names=c("Age","Income","SingleParent","EnglishFirst","UnstableHousing",
              "Distress","ChildMaltreatment","IPV", "Education_elementary","Education_highschool",
              "Education_postsecondary","Ethnicity_white","Ethnicity_indigenous","Ethnicity_mixed",
              "Ethnicity_asian","Ethnicity_other")

# X is the dataframe with covariates, Y is the vector of response values
# W is the vector of binary (0/1) treatment indicators
# W.hat is the propensity score of treatment received. 
# To tune all hyperparameters via cross-validation, replace "none" with "all"
# To see default h@yperparameter values, use the ?causal_forest command

CBCL_crf = causal_forest(X=CBCL_data[,covariate_names],
            Y=CBCL_data$external_tscore, W=CBCL_data$TreatGroup,num.trees = 4000, W.hat = 0.5,
            tune.parameters="none")

# show variable importance in the forest (i.e. the percentage of time a covariate was used in causal tree splits
varimp=variable_importance(CBCL_crf)
rownames(varimp)=names(CBCL_data[,covariate_names])
print(varimp)
```

```text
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
```

**An example of a Causal Tree**

```r
plot(get_tree(CBCL_crf,3)) ## this reproduces Figure 2
```
<picture>
  <source media="(prefers-color-scheme: light)" srcset="Causal%20Tree%20Example.png">
  <img src="Causal%20Tree%20Example.png" alt="CATE Histogram">
</picture>

```r
# CATEs creates a data frame of several causal forest outputs
# getting the CATE values, use estimate.variance=T to get associated variance
CATEs=predict(CBCL_crf,estimate.variance = T)

# attach the CATE estimates to the CBCL data set
CBCL_data$tau_hat=CATEs$predictions
head(round(CBCL_data$tau_hat,2))
```

```text
## [1] -1.24 -3.68 -2.64 -2.56 -3.73 -2.90
```

```r
# attach the CATE variance estimates to the CBCL data set
CBCL_data$var_tau=CATEs$variance.estimates
head(round(CBCL_data$var_tau,2))
```

```text
## [1] 4.88 3.64 2.91 2.04 2.44 1.52
```

```r
# printing the value of the average treatment effect and
# its associated 95% confidence interval
ATE=average_treatment_effect(CBCL_crf,target.sample = "all")
print(round(ATE,2))
```

```text
## estimate  std.err 
##    -2.25     0.73
```

```r
cat(round(ATE[1]-1.96*ATE[2],2),round(ATE[1]+1.96*ATE[2],2))
```

```text
## -3.69 -0.82
```

```r
## use this library for plotting
suppressMessages(suppressWarnings(library(ggplot2)))

# define the CATE histogram plot
# please modify as necessary for your own data
tau_plot = ggplot(data=CBCL_data,aes(x=tau_hat)) +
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

# show the CATE histogram plot
tau_plot
```

<picture>
  <source media="(prefers-color-scheme: light)" srcset="CATE%20Histogram.png">
  <img src="CATE%20Histogram.png" alt="CATE Histogram">
</picture>

# Causal Forest Code Part 2.R Begins Here


This code fits a generalized additive model with 2 spline terms and 9 linear terms. This allows us to gauge how the CATE values vary across different covariate values. The associated regression summary output and a plot of the spline terms are shown. Readers are encouraged to examine the visual relationship between the CATEs and numeric variables in their own data.


```r
# run this code only with the imputed dataset    
# for covariates that have missing observations
# for CDI results, use CDI instead of CBCL
# install.packages("mgcv") ##install package if needed

suppressMessages(suppressWarnings(library(mgcv))) ##load package for GAM fitting


## be sure to set the working directory first
CBCL_imputed=readRDS("~/BCHCP/Datasets/CBCL_imputed_synthetic_data.RDS")

# make sure CBCL_data is still loaded into your environment before
# running the code below


# ensuring that the CATE values from the causal forest are included in the
# imputed dataset
CBCL_imputed$tau_hat = CBCL_data$tau_hat

## Ensuring the categorical variables have correct baseline level for regression analysis
CBCL_imputed$Education = as.factor(CBCL_imputed$Education)
CBCL_imputed$Education = factor(CBCL_imputed$Education,levels=c("Post-Secondary","Elementary","High School"))
CBCL_imputed$Ethnicity = as.factor(CBCL_imputed$Ethnicity)
CBCL_imputed$Ethnicity = factor(CBCL_imputed$Ethnicity,levels=c("White","Indigenous",
                                                                "Mixed", "Asian","Other"))
## make sure the code for the causal forests has been executed before
## running the code below



CBCL_model = gam(tau_hat~s(Age)+SingleParent+s(Income)+EnglishFirst+
                   UnstableHousing+Distress+ChildMaltreatment+
                   IPV+Education+Ethnicity,data=CBCL_imputed)

summary(CBCL_model) ## see Table 6

model_summary <- summary(CBCL_model) ##saving model summary to an object
## saving the effective degrees of freedom from the splines to add to plot
edf_values <- model_summary$s.table[, "edf"]
par(mfrow=c(1,2),oma=c(1,1,2,1)) ##makes two plots appear side-by-side

plot(CBCL_model, select = 1,
     xlab = "Age (Years)",
     ylab=paste("s(Age, ","edf = ",as.numeric(round(edf_values[1],2)),")",sep=""),
     main = "Age Spline + 95% Pointwise CIs",cex.lab = 1.5,font.axis=1)
legend("topleft",legend=c("Spline","Bounds"),lty=c(1,2),
       cex=0.75,bty="n")

plot(CBCL_model, select = 2,
     xlab = "Annual Income (CAD)",
     ylab = paste("s(Annual Income, ","edf = ",as.numeric(round(edf_values[2],2))
                  ,")",sep=""),
     main = "Income Spline + 95% Pointwise CIs",cex.lab = 1.5,font.axis=1)
legend(x=25000,y=0.0,legend=c("Spline","Bounds"),lty=c(1,2),cex=0.75,
       bty="n")

## optional, adds title to plot
mtext(bquote(bold("Problem Behaviour: CBCL")),outer=T,cex=1.5,line=0.01) 
```

<picture>
  <source media="(prefers-color-scheme: light)" srcset="Spline%20Plot.png">
  <img src="Spline%20Plot.png" alt="CATE Histogram">
</picture>

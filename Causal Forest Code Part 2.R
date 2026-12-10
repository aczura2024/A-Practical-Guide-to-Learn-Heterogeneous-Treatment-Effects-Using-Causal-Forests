## run this code only with the imputed dataset    
## for covariates that have missing observations
## for CDI results, use CDI instead of CBCL

# install.packages("mgcv") ##install package if needed
library(mgcv) ##load package for GAM fitting

## be sure to set the working directory first
CBCL_imputed=readRDS("~/BCHCP/Datasets/CBCL_imputed_synthetic_data.RDS")


## Ensuring the categorical variables have correct baseline level for regression analysis
CBCL_imputed$Education = as.factor(CBCL_imputed$Education)
CBCL_imputed$Education = factor(CBCL_imputed$Education,levels=c("Post-Secondary","Elementary","High School"))
CBCL_imputed$Ethnicity = as.factor(CBCL_imputed$Ethnicity)
CBCL_imputed$Ethnicity = factor(CBCL_imputed$Ethnicity,levels=c("White","Indigenous",
                                                                "Mixed", "Asian","Other"))


##make sure the code for the causal forests has been executed before
##running the code below
CBCL_model = gam(tau_hat~s(Age)+SingleParent+s(Income)+EnglishFirst+
                   UnstableHousing+Distress+ChildMaltreatment+
                   IPV+Education+Ethnicity,data=CBCL_imputed)

summary(CBCL_model)

# The following output should be produced:

# Family: gaussian 
# Link function: identity 
#
# Formula:
# tau_hat ~ s(Age) + SingleParent + s(Income) + EnglishFirst + 
#     UnstableHousing + Distress + ChildMaltreatment + IPV + Education + 
#     Ethnicity

# Parametric coefficients:
#                     Estimate Std. Error t value Pr(>|t|)    
# (Intercept)          -2.94631    0.08792 -33.513  < 2e-16 ***
# SingleParent         -0.16492    0.07423  -2.222  0.02671 *  
# EnglishFirst         -0.00448    0.10029  -0.045  0.96438    
# UnstableHousing      -0.20605    0.04272  -4.824 1.83e-06 ***
# Distress              2.51016    0.04365  57.507  < 2e-16 ***
# ChildMaltreatment    -0.07086    0.04211  -1.683  0.09302 .  
# IPV                   0.13457    0.04251   3.165  0.00164 ** 
# EducationElementary  -0.12558    0.05920  -2.121  0.03436 *  
# EducationHigh School  0.23650    0.05673   4.169 3.55e-05 ***
# EthnicityIndigenous   0.31723    0.04919   6.449 2.47e-10 ***
# EthnicityMixed        0.21723    0.07630   2.847  0.00458 ** 
# EthnicityAsian        0.13610    0.12128   1.122  0.26228    
# EthnicityOther        0.17919    0.09798   1.829  0.06798 .  
# ---
# Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
#
# Approximate significance of smooth terms:
#            edf Ref.df     F p-value    
# s(Age)    7.305  8.353 93.11  <2e-16 ***
# s(Income) 4.250  5.270 82.25  <2e-16 ***
# ---
# Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

# R-sq.(adj) =  0.921   Deviance explained = 92.4%
# GCV = 0.21702  Scale est. = 0.20769   n = 571

model_summary <- summary(CBCL_model) ##saving model summary to an object
##saving the effective degrees of freedom from the splines to add to plot
edf_values <- model_summary$s.table[, "edf"]
par(mfrow=c(1,2),oma=c(1,1,2,1)) ##makes two plots appear side-by-side

#-----------------------------------------------------------------------------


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

##optional, adds title to plot
mtext(bquote(bold("Problem Behaviour: CBCL")),outer=T,cex=1.5,line=0.01) 

# This outputs Spline_Plot.png



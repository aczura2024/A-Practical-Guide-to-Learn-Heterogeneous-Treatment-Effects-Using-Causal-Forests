# run this code only with the imputed dataset    
# for covariates that have missing observations
# install.packages("mgcv") ##install package if needed

suppressMessages(suppressWarnings(library(mgcv))) ##load package for GAM fitting


# be sure to set the working directory first
CBCL_imputed=readRDS("~/BCHCP/Datasets/CBCL_imputed_synthetic_data.RDS")

# make sure CBCL_data is still loaded into your environment before
# running the code below

# ensuring that the CATE values from the causal forest are included in the
# imputed dataset
CBCL_imputed$tau_hat = CBCL_data$tau_hat

# Ensuring the categorical variables have correct baseline level for regression analysis
CBCL_imputed$Education = as.factor(CBCL_imputed$Education)
CBCL_imputed$Education = factor(CBCL_imputed$Education,levels=c("Post-Secondary","Elementary","High School"))
CBCL_imputed$Ethnicity = as.factor(CBCL_imputed$Ethnicity)
CBCL_imputed$Ethnicity = factor(CBCL_imputed$Ethnicity,levels=c("White","Indigenous",
                                                                "Mixed", "Asian","Other"))

# make sure the code for the causal forests has been executed before
# running the code below
CBCL_model = gam(tau_hat~s(Age)+SingleParent+s(Income)+EnglishFirst+
                   UnstableHousing+Distress+ChildMaltreatment+
                   IPV+Education+Ethnicity,data=CBCL_imputed)

summary(CBCL_model) ## see Table 6

model_summary <- summary(CBCL_model) # saving model summary to an object

# saving the effective degrees of freedom from the splines to add to plot
edf_values <- model_summary$s.table[, "edf"]
par(mfrow=c(1,2),oma=c(1,1,2,1)) # makes two plots appear side-by-side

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

# optional, adds title to plot
mtext(bquote(bold("Problem Behaviour: CBCL")),outer=T,cex=1.5,line=0.01) 


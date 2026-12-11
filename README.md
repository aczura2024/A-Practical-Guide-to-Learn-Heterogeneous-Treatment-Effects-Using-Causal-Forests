This project supplements the paper A Practical Guide to Learn Heterogeneous Treatment Effects Using Causal Forests. The code files are divided into 2 parts. 

1. First, please run the file "Causal Forest Code Part 1.R". This file imports the synthetic dataset and defines some additional variables. It then fits a causal forest model
   and illustrates some key outputs, including the variable importance measures, average treatment effect and a plot of the distribution of the CATE values.

2. Second, please run the file "Causal Forest Code Part 2". Make sure you have the tau_hat variable from the first script, as this is needed for the regression analysis. This code fits a generalized additive model with 2 spline terms and 9 linear terms. This allows us to gauge how the CATE values vary across different covariate values. The associated regression summary output and a plot of the spline terms are shown. Readers are encouraged to examine the visual relationship between the CATEs and numeric variables in their own data. If scatterplots show a linear trend, it is recommended to use the lm() function in R to use ordinary linear regression. 

The attached file "Causal Forest Workflow.html" illustrates the steps in a single document, readers may view this if they wish. 

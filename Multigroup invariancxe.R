#How to conduct MultiGroup analysis
#First, test the model as a regular CFA with everyone in the dataset
#This model will tell you if you have problems with your CFA
#This model is the least restrictive
#Do not use grouping variables

#Second, test each group separately with the same CFA structure to determine 
#that each individual group fits ok.
#Fit indices often decrease slightly here, because sample size is smaller 
#(which usually has a bit more error variance).
#Mainly, you are looking for models that completely break down
#You could have a poor fitting CFA overall and use this step to see if that’s 
#because one group just does not fit.



#install.packages
library(devtools)
library(lavaan)
library(rio)

#create a simple data object
MGCFA.data <-For_CFA_a_data

#displays headings
head(MGCFA.data)

#start with the apriori hypothesized model

#estimate a 2 factor model with all participants
# this code below regresses (loads) variables onto to factors - A1 and A2

overall.model <- '
A1 =~ a1 + a2 + a3 + a4 + a5 + a6 + a7 + a20+ a21 + a22 + a23 + a24 + a25 + a26
+ a27 + a28 + a29
A2 =~ a8 + a9 + a10 + a11 + a12 + a13 + a14 + a15 + a16 + a17 + a18 + a19'

# this creates an object called "overall.fit" which is a confirmatory factor
# analysis of the model above - NEW: meanstructure = TRUE Gives you the 
# intercepts and means in the model.
#You want to turn that one at the beginning, and you are first examining models 
#with means, so you can tell if you have bad parameters at the start.

overall.fit <- cfa(model = overall.model,
                   data = MGCFA.data, 
                   meanstructure = TRUE) ##this is important 
overall.fit

summary(overall.fit, 
        standardized = TRUE, 
        rsquare = TRUE)

# provides the fit indices listed in green
fitMeasures(overall.fit, fit.measures = c("cfi", "tli", "rmsea", "srmr"))

# knitr package creates great tables

library(knitr)
table_fit <- matrix(NA, nrow = 9, ncol = 6)
colnames(table_fit) = c("Model", "X2", "df", "CFI", "RMSEA", "SRMR")
table_fit[1, ] <- c("Overall Model", round(fitmeasures(overall.fit, 
                                                       c("chisq", "df", "cfi",
                                                         "rmsea", "srmr")),3))

#displays the table
kable(table_fit)

#creates a figure of the model
semPaths(overall.fit, 
         whatLabels = "std", 
         edge.label.cex = 1,
         layout = "tree")

#Second, test each group separately with the same CFA structure to determine 
#that each individual group fits ok.
#Fit indices often decrease slightly here, because sample size is smaller 
#(which usually has a bit more error variance).
#Mainly, you are looking for models that completely break down
#You could have a poor fitting CFA overall and use this step to see if that’s 
#because one group just does not fit.

#model for males
male.fit <- cfa(model = overall.model,
               data = MGCFA.data[MGCFA.data$gender == 2.00 , ], 
               meanstructure = TRUE)
summary(male.fit,
        standardized = TRUE, 
        rsquare = TRUE, 
        fit.measure = TRUE)

fitMeasures(male.fit, fit.measures = c("cfi", "tli", "rmsea", "srmr"))

#model for females
female.fit <- cfa(model = overall.model,
                data = MGCFA.data[MGCFA.data$gender == 1.00 , ], 
                meanstructure = TRUE)
summary(female.fit,
        standardized = TRUE, 
        rsquare = TRUE, 
        fit.measure = TRUE)

fitMeasures(female.fit, fit.measures = c("cfi", "tli", "rmsea", "srmr"))

#add the fit table
table_fit[2, ] <- c("Male Model", round(fitmeasures(male.fit, 
                                                   c("chisq", "df", "cfi",
                                                     "rmsea", "srmr")),3))

table_fit[3, ] <- c("Female Model", round(fitmeasures(female.fit, 
                                                     c("chisq", "df", "cfi",
                                                       "rmsea", "srmr")),3))

kable(table_fit)

#testing configural invariance
#Equal Form / Configural Invariance
#In this model, you put the two groups together into the same model.
#You do not force any of the paths to be the same, but you are forcing the model 
#picture to be the same.
#You are testing if both groups show the same factor structure (configuration).

configural.fit <- cfa(model = overall.model,
                      data = MGCFA.data,
                      meanstructure = TRUE,
                      group = "gender") #telling R what the group variable is
summary(configural.fit)
      

fitMeasures(configural.fit, fit.measures = c("cfi", "tli", "rmsea", "srmr"))

table_fit[4, ] <- c("Configural Model", round(fitmeasures(configural.fit, 
                                                      c("chisq", "df", "cfi",
                                                        "rmsea", "srmr")),3))


semPaths(configural.fit, 
         whatLabels = "std", 
         edge.label.cex = 1,
         layout = "tree")

kable(table_fit)

# Metric Invariance- Are the factor loadings the same?
# In this model, you are forcing all the factor loadings (regression weights) 
# to be exactly the same.
# This step will tell you if the groups have the same weights for each question 
#– or if some questions have different signs or strengths.

metric.fit <- cfa(model = overall.model,
                  data = MGCFA.data,
                  meanstructure = TRUE,
                  group = "gender",
                  group.equal = c("loadings"))# telling R to force loadings to be 
                                              # equal across groups
summary(metric.fit,
        standardized = TRUE, 
        rsquare = TRUE)

fitMeasures(metric.fit, fit.measures = c("cfi", "tli", "rmsea", "srmr"))

table_fit[5, ] <- c("Metric Model", round(fitmeasures(metric.fit, 
                                                      c("chisq", "df", "cfi",
                                                        "rmsea", "srmr")),3))

kable(table_fit)

# Scalar Invariance In this model, you are forcing the intercepts of the 
# items to be the same. This step will tell you if items have the same 
# starting point – remember that the y-intercept is the mean of the item.
# If a MG model is going to indicate non-invariance – this step is 
# often the one that breaks.

scalar.fit <- cfa(model = overall.model,
                  data = MGCFA.data,
                  meanstructure = TRUE,
                  group = "gender",
                  group.equal = c("loadings", "intercepts")) #forcing loadings
                                                            # and intercpets 
                                                      #to be equal across groups
summary(scalar.fit,
        standardized = TRUE, 
        rsquare = TRUE)
table_fit[6, ] <- c("Scalar Model", round(fitmeasures(scalar.fit, 
                                                      c("chisq", "df", "cfi",
                                                        "rmsea", "srmr")),3))

kable(table_fit)

#STRICT Invariance
# This step will tell you if items have the same starting point – 
# remember that the y-intercept is the mean of the item.
# If a MG model is going to indicate non-invariance – 
#this step is often the one that breaks.

strict.fit <- cfa(model = overall.model,
                  data = MGCFA.data,
                  meanstructure = TRUE,
                  group = "gender",
                  group.equal = c("loadings", "intercepts", "residuals"))
# here we are forcing loadings, intercepts and residuals to be equal acroos
# groups
summary(strict.fit,
        standardized = TRUE, 
        rsquare = TRUE)

table_fit[7, ] <- c("Strict Model", round(fitmeasures(strict.fit, 
                                                      c("chisq", "df", "cfi",
                                                        "rmsea", "srmr")),3))

kable(table_fit)



##write out partial codes
partial_syntax <- paste(colnames(MGCFA.data)[3:16], #all the columns
                        "~~", #residuals
                        colnames(MGCFA.data)[3:16]) #all columns again 
partial_syntax


CFI_list  <- 1:length(partial_syntax)
names(CFI_list) <- partial_syntax

for (i in 1:length(partial_syntax)){
  
  temp <- cfa(model = overall.model, 
              data = MGCFA.data,
              meanstructure = TRUE,
              group = "gender",
              group.equal = c("loadings", "intercepts", "residuals"),
              group.partial = partial_syntax[i])
  
  CFI_list[i] <- fitmeasures(temp, "cfi")
}
which.max(CFI_list)


strict.fit2 <- cfa(model = overall.model,
                   data = MGCFA.data,
                   meanstructure = TRUE,
                   group = "gender",
                   group.equal = c("loadings", "intercepts", "residuals"), 
                   group.partial = c("a6 ~~ a6"))
summary(strict.fit2,
        standardized = TRUE, 
        rsquare = TRUE, 
        fit.measure = TRUE)

table_fit[8, ] <- c("Strict2 Model", round(fitmeasures(strict.fit2, 
                                                      c("chisq", "df", "cfi",
                                                        "rmsea", "srmr")),3))

kable(table_fit)



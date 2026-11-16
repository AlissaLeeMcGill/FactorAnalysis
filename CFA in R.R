library(psych) #opens the psych library
attach(WM_for_cfa) #ensures the data set is being used without 
#having to type it in each time

#descriptives of the variables in x
summary(WM_for_cfa)


library(lavaan)
library(semPlot)

#lavaan will chose the first variable in the equation as the marker varialble
test.model <-'Span =~ rspan + ospan + cspan 
              CE =~ ABCD + aspan + DigRec'
fit1 <- cfa(test.model, data = WM_for_cfa)
summary(fit3, fit.measure = T, standardized = T, rsquare=T)
semPaths(fit3, 'std')

new.markers <-'Span =~ ospan + cspan + rspan
              CE =~ ABCD + aspan + DigRec'
fit2 <- cfa(new.markers, data = WM_for_cfa)
summary(fit2, fit.measure = T, standardized = T, rsquare=T)
semPaths(fit2, 'std')

# a model in which one indicator - manifest variable - cross loads

test.model2 <-'Span =~ rspan + ospan + cspan 
              CE =~ ABCD + aspan + DigRec + ospan'

fit3 <- cfa(test.model2, data =  WM_for_cfa)
summary(fit3, fit.measure = T, standardized = T, rsquare=T)
semPaths(fit3, 'std')



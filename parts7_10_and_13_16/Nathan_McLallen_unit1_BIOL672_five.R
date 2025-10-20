# Nathan McLallen, MacOS Sonoma 14.6.1
# This program covers questions 13-16 (PCA, factor analysis, scatterplpot and kmeans, model fitting)
# Libraries: ggplot2, MASS, mclust, mixtools
# Before running, change the working directory of RStudio to the one with this program (Session->Set Working Directory->To Source File Location)
# Required input file is cervical_cancer_behavior_risk.csv (must be in same folder as this program)
# Output files are: Program_five_results.txt including test results and interpretation
#PrinCompPlots.pdf which includes a scree plot, biplot, scatterplot colored by the data, and scatterplot colored by kmeans clustering
# Distribution fit plots which show the data for attitude_consistency, it's distribution in black, and normal, lognormal, poisson, and GMM fit to the data in red.

print("Program five started")
library('ggplot2')
library(MASS)
library(mclust)
library('mixtools')

# Load in the data
mainData = read.csv("cervical_cancer_behavior_risk.csv", header=TRUE)

# Create an outputs folder if it doesn't exist
if (!dir.exists("./outputs")){
  dir.create("./outputs")
}

# Perform princial component analysis without the categorical variable
noCategorical = subset(mainData, select = -ca_cervix)
myPrinComp = princomp(noCategorical, cor=TRUE)
pcaDF = data.frame(myPrinComp$scores)
# Add in the categorical variable so it can be used for the scatterplot
pcaDF$ca_cervix = mainData$ca_cervix

# Perform factor analysis
myFacAnal= factanal(noCategorical, 5, rotation="varimax")

# Perform K means clustering with the PCA
myKMeans = kmeans(noCategorical, centers = 2, nstart = 25)
pcaDF$kMeans = myKMeans$cluster

# Fit the attitude_consistency to four different distributions
normalFit = fitdistr(mainData$attitude_consistency, "normal")
normalBIC = BIC(normalFit)
logNormFit = fitdistr(mainData$attitude_consistency, "lognormal")
logNormBIC = BIC(logNormFit)
poissonFit = fitdistr(mainData$attitude_consistency, "poisson")
poissonBIC = BIC(poissonFit)
gmmFit = normalmixEM(mainData$socialSupport_appreciation)
gmmLogLik = gmmFit$loglik
gmmBIC = -2*gmmLogLik+4*log(72)

# Plot a scree plot, biplot, and scatterplots colored by diagnosis and Kmeans clustering to a pdf
pdf(file = "./outputs/PrinCompPlots.pdf", width = 9, height = 6) 
plot(myPrinComp, type="lines")
biplot(myPrinComp, var.axes = FALSE)
# This code for graphing the PCA scatterplot is from the Gemini AI
ggplot(pcaDF, aes(x= Comp.1, y = Comp.2, color=ca_cervix)) + geom_point() + labs(x = "Prin Comp 1", y = "Prin Comp 2", title = "Colored by real data")
ggplot(pcaDF, aes(x= Comp.1, y = Comp.2, color=kMeans)) + geom_point() + labs(x = "Prin Comp 1", y = "Prin Comp 2", title = "Colored by K means cluster")
dev.off()

# Plot the probability distribution fits to a pdf
pdf(file = "./outputs/DistributionFitPlots.pdf", width = 9, height = 6) 
ggplot(mainData, aes(x=attitude_consistency)) + geom_histogram(aes(y=..density..)) + geom_density() + stat_function(fun=dnorm, color="red", args=list(mean = normalFit$estimate[1], sd = normalFit$estimate[2])) 
ggplot(mainData, aes(x=attitude_consistency)) + geom_histogram(aes(y=..density..)) + geom_density() + stat_function(fun=dlnorm, color="red", args=list(mean = logNormFit$estimate[1], sd = logNormFit$estimate[2])) 
ggplot(mainData, aes(x=attitude_consistency)) + geom_histogram(aes(y=..density..)) + geom_density() + stat_function(fun=dpois, n=72, color="red", args=list(lambda = poissonFit$estimate[1]) )
ggplot(mainData, aes(x=attitude_consistency)) + geom_histogram(aes(y=2*(..density..))) + geom_density(aes(y=2*(..density..))) + 
  stat_function(fun=dnorm, color="red", args=list(mean = gmmFit$mu[1], sd = gmmFit$sigma[1])) + 
  stat_function(fun=dnorm, color="red", args=list(mean = gmmFit$mu[2], sd = gmmFit$sigma[2]))
dev.off()

# Print all results and interpretation to a txt file
sink(file = "./outputs/Program_five_results.txt")
print(loadings(myPrinComp))
cat("\n\nThe scree plot shows that the PCA was reasonably succesfull because the first two components explain significantly more variance than the other components. Across the components, no one variable stands out as having particularly impactful loading variables. The first PC focuses on the social support and empowerment features while the second component focuses on the different norm and perception variables. This also further indicates that features in the same category are correlated with each other.\n\n\n")
print(myFacAnal, sort=TRUE)
cat("\n\nThe best factor explains about a quarter of the total variance. Three factors have SS loading values greater than 1, indicating that they are significant and explain more variance then any individual variable in the original dataset. Similar to the PCA, the social support and empowerment variables have similar loadings for the first factor. Generally, if two traits are far apart in their loadings for a factor that indicates a negative correlation, while close loadings indicate positive correlation between the two. Cumulatively, the 3 significant factors explain half of this datas variance, so it was reasonably succesfull.\n\n\n")
cat("Normal distribution log likelihood:\n")
print(logLik(normalFit))
cat("\nLognormal distribution log likelihood:\n")
print(logLik(normalFit))
cat("\nPoisson distribution log likelihood:\n")
print(logLik(poissonFit))
cat("\nGMM log likelihood\n")
print(gmmLogLik)
cat("\nNormal distribution BIC:\n")
print(normalBIC)
cat("\nLognormal distribution BIC:\n")
print(logNormBIC)
cat("\nPoisson distribution BIC:\n")
print(poissonBIC)
cat("\nGMM BIC\n")
print(gmmBIC)
cat("\nThe normal distribution had a log likelihood closer to 0 and the lowest BIC, indicating that it is the best model out of these 4 for the distribution of attitude consistency. Out of the 4, GMM had the worst log likelihood and BIC scores, meaning that there is no evidence for latency with this variable.")
sink()




# Nathan McLallen, MacOS Sonoma 14.6.1
# This program covers questions 7-10 (manova, multiple regressions, ANCOVA)
# Libraries: None
# Before running, change the working directory of RStudio to the one with this program (Session->Set Working Directory->To Source File Location)
# Required input file is cervical_cancer_behavior_risk.csv (must be in same folder as this program)
# Output file is Program_four_results.txt containing all test results and interpretation

print("Program four started")

# Load in the data
mainData = read.csv("cervical_cancer_behavior_risk.csv", header=TRUE)

# Create an outputs folder if it doesn't exist
if (!dir.exists("./outputs")){
  dir.create("./outputs")
}

# Manova for the different behavior variables vs cancer diagnosis
manovaResults = manova(cbind(behavior_sexualRisk, behavior_eating, behavior_personalHygine) ~ ca_cervix, data = mainData)


# Multiple regression for all the data
multRegResultsOne = lm(motivation_willingness ~ socialSupport_emotionality + socialSupport_appreciation + socialSupport_instrumental, data = mainData)
# Multiple regression just for those with cancer
cancerOnlyData = mainData[mainData$ca_cervix == 1, ]
multRegResultsTwo = lm(motivation_willingness ~ socialSupport_emotionality + socialSupport_appreciation + socialSupport_instrumental, data = cancerOnlyData)

# Average three social support variables to make a composite variable and perform ANCOVA
mainData$socialSupport_average = (mainData$socialSupport_emotionality + mainData$socialSupport_appreciation + mainData$socialSupport_instrumental) / 3
covResults = aov(ca_cervix ~ attitude_consistency + socialSupport_average, data=mainData)

# Print all results and interpretation to a txt file
sink(file = "./outputs/Program_four_results.txt")
cat("MANOVA results:\n")
print(summary(manovaResults))
cat("\n\nIndividual ANOVA results from MANOVA:\n")
print(summary.aov(manovaResults))
cat("These MANOVA results indicate that both sexual risk and personal hygiene are correlated with cervical cancer at the 0.001 level, while eating only had a P value of 0.09. Combining the three results in by far the lowest P value, multiple orders of magnitude smaller than the correlation of any individual factors")
cat("\n\n\n\nMultiple regression for all individuals:")
print(summary.lm(multRegResultsOne))
cat("\nMultiple regression only for those with cancer:")
print(summary.lm(multRegResultsTwo))
cat("When including those with and without cancer, social support can be a predictor for willingness, with a highly significant p value. However, only the emotionality aspect of social support appears to play a role in this, being the only individual variable with a significant p value. However, the R2 of this model is poor at 0.5, indicating it is not a very good predictor. When only looking at those with cervical cancer, their is no predictive value with an even lower R2 and no significant P values.\n\n\n")
cat("ANCOVA with cancer as the dependent variable and the social support composite as the covariate:\n")
print(summary(covResults))
cat("\nattitude_consistency is not a significant predictor of cancer when controlling for social support, with a p value of 0.27. However, the opposite (social support as a predictor for cancer) is significant with a p value of 0.011")
sink()




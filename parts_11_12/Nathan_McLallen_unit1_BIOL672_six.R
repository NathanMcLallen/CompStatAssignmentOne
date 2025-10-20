# Nathan McLallen, MacOS Sonoma 14.6.1
# This program covers questions 11-12 (Iris data comparisons and purchase analysis)
# Libraries: ggplot2, dplyr
# Before running, change the working directory of RStudio to the one with this program (Session->Set Working Directory->To Source File Location)
# Required input files are iris_csv_purchase.csv, iris_tab.txt, iris_tab_misclass.txt, iris_tab_randclass.txt, iris_tab_smnoise.txt  (must be in same folder as this program)
# Output files are Program_six_results.txt containing petal size vs species ANOVAs for normal and corrupted iris datasets and interpretation for the PurchasePlots.pdf bar charts for likelytobuy, percent sold, and attractiveness for different Iris colors

print("Program six started")
library(ggplot2)
library(dplyr)

# Load in the data
normalData = read.table("./iris_tab.txt",header=TRUE)
misClassData = read.table("./iris_tab_misclass.txt",header=TRUE)
randClassData = read.table("./iris_tab_randclass.txt",header=TRUE)
noiseData = read.table("./iris_tab_smnoise.txt",header=TRUE)

# Create a new column for petal size with each dataset
normalData$petal_size = normalData$petal_length * normalData$petal_width
misClassData$petal_size = misClassData$petal_length * misClassData$petal_width
randClassData$petal_size = randClassData$petal_length * randClassData$petal_width
noiseData$petal_size = noiseData$petal_length * noiseData$petal_width

# Prepare the data for ANOVA
normalData$species = as.factor(normalData$species)
misClassData$species = as.factor(misClassData$species)
randClassData$species = as.factor(randClassData$species)
noiseData$species = as.factor(noiseData$species)

# Perform ANOVA for petal size vs species for each dataset
normalAnova = aov(petal_size ~ species, data = normalData)
misClassAnova = aov(petal_size ~ species, data = misClassData)
randClassAnova = aov(petal_size ~ species, data = randClassData)
noiseAnova = aov(petal_size ~ species, data = noiseData)

# Load in the purchase data
purchaseData = read.csv("./iris_csv_purchase.csv", header = TRUE)


# Create an outputs folder if it doesn't exist
if (!dir.exists("./outputs")){
  dir.create("./outputs")
}

#ChatGPT helped write this code to extract the mean/fraction for attractiveness, likelytobuy, and sold for each color and graph it
colorVsLikely = purchaseData %>% group_by(color) %>% summarise(meanLikely = mean(likelytobuy))
colorVsSold = purchaseData %>% group_by(color) %>% summarise(percentBought = mean(sold) * 100)
colorVsAttract = purchaseData %>% group_by(color) %>% summarise(meanAttract = mean(attractiveness))
pdf(file = "./outputs/PurchasePlots.pdf", width = 9, height = 6) 
ggplot(colorVsLikely, aes(x=color, y=meanLikely, fill = color)) + geom_col() + labs(x = "Iris color", y = "Average likelihood to buy")
ggplot(colorVsSold, aes(x=color, y=percentBought, fill = color)) + geom_col() + labs(x = "Iris color", y = "Percent of flower purchased")
ggplot(colorVsAttract, aes(x=color, y=meanAttract, fill = color)) + geom_col() + labs(x = "Iris color", y = "Average attractiveness")
dev.off()

# Print ANOVA results and interpretation for those and the bar charts to a txt file.
sink(file = "./outputs/Program_six_results.txt")
cat("Petal size (length*width) vs species ANOVA results:\n\n")
cat("Normal iris data:\n")
print(summary(normalAnova))
cat("\n\nMisclassified iris data:\n")
print(summary(misClassAnova))
cat("\n\nRandomly classified iris data:\n")
print(summary(randClassAnova))
cat("\n\nSM noise iris data:\n")
print(summary(noiseAnova))
cat("\n\n This simple ANOVA is not sensitive to the misclassifications or noise datasets, with the P values being extremely low along with the normal data. However, the randomly classified data resulted in a P value of almost one, which would be expected.")
cat("\n\nThe plots comparing attractiveness and likelyhood to buy for each iris color indicates that attractiveness and percent of flowers sold is the same for each color. However, the average likelytobuy value is much higher for blue and red flowers, indicating that the likelytobuy ranking is not indicative of actual customer behavior.")
sink()




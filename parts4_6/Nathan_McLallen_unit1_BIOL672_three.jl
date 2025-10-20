# Nathan McLallen, MacOS Sonoma 14.6.1
# This program covers questions 4-6 (Oneway ANOVA, error bar chart, pairwise T tests and corrections, Kruskal Wallis, Pearson and Spearman Rank, KS test, linear regression)
# Libraries: GLM, HypothesisTests, CSV, DataFrames, Statistics, Plots, StatsBase, MultipleTesting
# Input file: insurance.csv (must be in same folder as this program)
# Output files are Program_three_results which contain all test results and interpretation (including interpreation of graphs), regions.pdf which is a bar chart, and age_charges_scatterplot.pdf

println("program three started")

using GLM, HypothesisTests, CSV, DataFrames, Statistics, Plots, StatsBase, MultipleTesting

# Read in the data and do an ANOVA comparing insurance charges in the different regions
mainData = CSV.read("insurance.csv", DataFrame)
regionGroups = [mainData.charges[mainData.region .== g] for g in levels(mainData.region)]
anovaResults = OneWayANOVATest(regionGroups)

# Make an outputs folder if it doesn't exist
if  !isdir("./outputs")
    mkdir("./outputs")
end

# Print the ANOVA results to an output file
open("./outputs/Program_three_results.txt", "w") do io
    println(io, "ANOVA results comparing charges between different regions (NW, NE, SW, SE) \n")
    println(io, anovaResults)
end

# Calculate mean and SD of charges for each region
regions = levels(mainData.region)
regionMeans = []
regionSDs = []
for regionList in regionGroups
    push!(regionMeans, mean(regionList))
    push!(regionSDs, std(regionList))
end

# Use the calculated means and SDs to make an error bar bar chart for the regions
chartColors = [:red, :blue, :green, :gray]
bar(regions, regionMeans, yerror=regionSDs, color=chartColors, title="Mean and Stdevs of charges in each region")
savefig("./outputs/regions.pdf")

# Perform pairwise T tests between each pair of regions
tTestList = ["NE/NW", "NE/SE", "NE/SW", "NW/SE", "NW/SW", "SE/SW"]
tTestIndices = [[1,2], [1,3], [1,4], [2,3], [2,4], [3,4]]
tResults = []
for pair in tTestIndices
    indexOne = pair[1]
    indexTwo = pair[2]
    testResult = EqualVarianceTTest(regionGroups[indexOne], regionGroups[indexTwo])
    push!(tResults, pvalue(testResult))
end
tResults = Float64.(tResults)

# Use two types of correction on the P values, print all the corrected and uncorrected P values to the output file, and give interpretation
bonCorrected = adjust(tResults, Bonferroni())
bhCorrected = adjust(tResults, BenjaminiHochberg())
open("./outputs/Program_three_results.txt", "a") do io
    println(io, "T test results (p values, no correction)")
    for i in 1:6
        println(io, string(tTestList[i], ": ", tResults[i]))
    end

    println(io, "\nT test results (p values, Bonferroni correction)")
    for i in 1:6
        println(io, string(tTestList[i], ": ", bonCorrected[i]))
    end

    println(io, "\nT test results (p values, BH correction)")
    for i in 1:6
        println(io, string(tTestList[i], ": ", bhCorrected[i]))
    end
    println(io, "\n T test interpretation:\nThe uncorrected P values include 2 below 0.05, Northwest vs Southeast and Southeast vs Southwest.")
    println(io, "After either correction, these 2 are no longer significant at the 0.05 level, although they still\nstand out as significantly lower then the rest")
end

# KruskalWallis tests for region. Pearson, spearman rank, KS, and linear regression for age vs charges.
KWTest = KruskalWallisTest(regionGroups...)
pearsonTest = cor(mainData.age, mainData.charges)
spearTest = corspearman(mainData.age, mainData.charges)
KSTest = ExactOneSampleKSTest(mainData.age, Normal(mean(mainData.age), std(mainData.age)))
linearRegression = lm(@formula(charges ~ age), mainData)

# Print results and interpretation
open("./outputs/Program_three_results.txt", "a") do io
    println(io, "\n\nKruskal Wallis results:")
    println(io, KWTest)
    println(io, string("\n\nPearson correlation test result: ", pearsonTest))
    println(io, string("\n\nSpearman rank test result: ", spearTest))
    println(io, "\nKS test of normality: ", KSTest)
    println(io, "\nR2 of Simple linear regression: ", r2(linearRegression))
    println(io, "\n The parametric Pearson test and the non-parametric Spearman rank test both indicated a non-significant correlation \nbetween age and insurance charges, however, the paramatric test did have a noticable lower P value which makes sense considering\nthat the KS test indicated that the charges don't fit a normal distribution.")
    println(io, "Additionally, the R2 value for the simple linear regression was also very low, further indicating no correlation between age and charges")
    println(io, "Regression is generally appropiate when you want to make predictions for future examples based off of the existing data")
end

# Plot a scatterplot for age and insurance charges including the linear regression line
myPlot = scatter(mainData.age, mainData.charges, xlabel="Age", ylabel="Charges", legend=false)
slope = coef(linearRegression)[2]
intercept = coef(linearRegression)[1]
regressionFunction(x) = slope * x + intercept
plot!(myPlot, mainData.age, regressionFunction.(mainData.age), linecolor=:orange)
savefig("./outputs/age_charges_scatterplot.pdf")




println("program three ended")

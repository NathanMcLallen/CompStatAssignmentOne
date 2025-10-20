# Nathan McLallen, MacOS Sonoma 14.6.1
# This program covers question 3 (analyzing random data)
# Libraries: Statistics and Plots
# Required input file is the RandomData.txt from program one (must be in same folder as this program)
# Output files are MeanSD.txt and histo.pdf which summarize the random data.

println("program two started")

using Statistics
using Plots

# Read the random data from the file created by program one
dataPoints = Integer[]
open("RandomData.txt", "r") do inputFile
    for entry in eachline(inputFile)
        entryInt = parse(Int, entry)
        push!(dataPoints, entryInt)
    end
end

# Calculate mean and SD for the data
dataMean = mean(dataPoints)
dataSD = std(dataPoints)

# Create an outputs folder if it doesn't exist
if  !isdir("./outputs")
    mkdir("./outputs")
end

# Print the mean and SD to an output txt file
open("./outputs/MeanSD.txt", "w") do outputFile
    println(outputFile, "Mean: $(dataMean)")
    println(outputFile, "Standard deviation: $(dataSD)")
end

# Create a histogram and save it to a pdf
histogram(dataPoints)
savefig("./outputs/histo.pdf")

println("Program two ended")

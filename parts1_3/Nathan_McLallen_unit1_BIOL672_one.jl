# Nathan McLallen, MacOS Sonoma 14.6.1
# This program covers question 2 (creating random data)
# No libraries needed
# No input files
# Output files are the RandomData.txt used in program two

println("program one started")

# Print 5000 random numbers from 1-1000 to an output file (uniform distribution)
open("RandomData.txt", "w") do dataFile
    for i in 1:5000
        println(dataFile, rand(1:1000))
    end
end

println("data created, program one ended")

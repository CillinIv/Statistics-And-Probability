setwd("D://Year 2//Semester2//StatisticsAndProbability//CA01")
dir()
data = read.table("data.txt", header = TRUE)

max(data$data [data$sample == "A"], na.rm = TRUE)

mean(data$data [data$sample == "A"], na.rm = TRUE)

min(data$data [data$sample == "A"], na.rm = TRUE)


sampleAMean <- function(data, Sample_Value) {
  return(mean(data$data [data$sample == Sample_Value], na.rm = TRUE))
}
setwd("D://Year 2//Semester2//StatisticsAndProbability//CA02")
dir()
dataSet = read.csv("Data.csv", header = TRUE)
attach(dataSet)



CA02 = function(){

cat("////////////////////////QUESTION 1/////////////////////////")

cat("\n")

boxplot(rent~townSize,
	xlab="Town Size",
	ylab="Rent Price",
	main = "Rent VS Town Size")

i = 3
cat("Average rent \n")

while(i <= 15){
	cat("townSize ")
	cat(i)
	cat(" : ")
	cat(mean(rent[townSize == i], na.rm = TRUE))
	cat("\n")
	i = i +1
}

cat("\n")

cat("////////////////////////QUESTION 1/////////////////////////")

cat("\n")
cat("\n")
cat("\n")
cat("\n")

cat("////////////////////////QUESTION 2/////////////////////////")

boxplot(rent[dwellingType == 1 | dwellingType == 2]~ dwellingType[dwellingType == 1 | dwellingType == 2],
	xlab="Dwelling Type",
	names=c("House","Apartmemt"),
	ylab="Rent Price",
	main = "Rent VS House and Apartment")

cat("\n")
cat("\n")

cat(" House : ")
cat(mean(rent[dwellingType == 1], na.rm = TRUE))


cat("\n")


cat(" Apartment : ")
cat(mean(rent[dwellingType == 2], na.rm = TRUE))

length(dwellingType[dwellingType == 1])
length(dwellingType[dwellingType == 2])

cat("\n")

cat("////////////////////////QUESTION 2/////////////////////////")


cat("\n")
cat("\n")
cat("\n")
cat("\n")
cat("\n")



cat("////////////////////////QUESTION 3/////////////////////////")	

cat("\n")
cat("\n")
cat("\n")

length(occupentType[occupentType == 1 & dwellingType == 1])
length(occupentType[occupentType == 1 & dwellingType == 2])

total = 28 + 53
ratio1 = (28 / total) * 100
ratio2 = (52 / total) * 100


cat("Occupent Type 1 \n")

cat("House ratio : Apartment ratio")
cat("\n")
cat(ratio1)
cat("            ")
cat(ratio2)



cat("\n")
cat("\n")


length(occupentType[occupentType == 2 & dwellingType == 1])
length(occupentType[occupentType == 2 & dwellingType == 2])

total = 28 + 21
ratio1 = (28/total)*100
ratio2 = (21/total) * 100

cat("Occupent Type 2 \n")

cat("House ratio : Apartment ratio")
cat("\n")
cat(ratio1)
cat("            ")
cat(ratio2)


cat("\n")
cat("\n")
cat("\n")


length(occupentType[occupentType == 3 & dwellingType == 1])
length(occupentType[occupentType == 3 & dwellingType == 2])


total = 36+ 26
ratio1 = (36/total)*100
ratio2 = (26/total) * 100

cat("Occupent Type 3 \n")

cat("House ratio : Apartment ratio")
cat("\n")
cat(ratio1)
cat("            ")
cat(ratio2)


cat("\n")
cat("\n")
cat("\n")


length(occupentType[occupentType == 4 & dwellingType == 1])
length(occupentType[occupentType == 4 & dwellingType == 2])


total = 32+ 16
ratio1 = (32/total)*100
ratio2 = (16/total) * 100

cat("Occupent Type 4 \n")

cat("House ratio : Apartment ratio")
cat("\n")
cat(ratio1)
cat("            ")
cat(ratio2)




cat("\n")
cat("\n")

cat("////////////////////////QUESTION 3/////////////////////////")

cat("\n")
cat("\n")


cat("\n")
cat("\n")

cat("////////////////////////QUESTION 4/////////////////////////")

cat("\n")
cat("\n")


cat("Management Company 1")
cat("\n")
cat("\n")

management1Houses= length(management[dwellingType == 1 & management ==1])
management1Apartments= length(management[dwellingType == 2 & management ==1])

houses1Percent = (management1Houses/(management1Apartments + management1Houses)) * 100
apartment1Percent = (management1Apartments/(management1Apartments + management1Houses)) * 100

cat("Management company 1s housing percent is: ")
cat(houses1Percent)

cat("\nManagement company 1s apartment percent is: ")
cat(apartment1Percent)

cat("\n")
cat("\n")
cat("Management Company 2")
cat("\n")
cat("\n")

management2Houses= length(management[dwellingType == 1 & management == 2])
management2Apartments= length(management[dwellingType == 2 & management == 2])

houses2Percent = (management2Houses/(management2Apartments + management2Houses)) * 100
apartment2Percent = (management2Apartments/(management2Apartments + management2Houses)) * 100

cat("Management company 2s housing percent is: ")
cat(houses2Percent)

cat("\nManagement company 2s apartment percent is: ")
cat(apartment2Percent)

cat("\n")
cat("\n")
cat("All Management Companys")
cat("\n")
cat("\n")

managementHouses= length(management[dwellingType == 1])
managementApartments= length(management[dwellingType == 2])

housesPercent = (managementHouses/(managementApartments + managementHouses)) * 100
apartmentPercent = (managementApartments/(managementApartments + managementHouses)) * 100

cat("Overall housing percent is: ")
cat(housesPercent)

cat("\nOverall apartment percent is: ")
cat(apartmentPercent)


cat("\n")
cat("\n")

cat("////////////////////////QUESTION 4/////////////////////////")

cat("\n")
cat("\n")



cat("\n")
cat("\n")

cat("////////////////////////QUESTION 5/////////////////////////")

cat("\n")
cat("\n")


cat("The average rent excluding other is: ")
cat(mean(rent[occupentType != 4], na.rm = TRUE))

cat("\n")

cat("\nThe average rent for occupentType 1 is: ")
cat(mean(rent[occupentType == 1], na.rm = TRUE))

cat("\n")

cat("\nThe average rent for occupentType 2 is: ")
cat(mean(rent[occupentType == 2], na.rm = TRUE))

cat("\n")

cat("\nThe average rent for occupentType 3 is: ")
cat(mean(rent[occupentType == 3], na.rm = TRUE))





cat("\n")
cat("\n")

cat("////////////////////////QUESTION 5/////////////////////////")

cat("\n")
cat("\n")

cat("\n")
cat("\n")

cat("////////////////////////QUESTION 6/////////////////////////")

cat("\n")
cat("\n")


boxplot(rent, previousRent,
	names=c("Rent","Previous Rent"),
	col=c("green","yellow"),
	xlab="Time",
	ylab="Rent Price",
	main="Rent VS Previous Rent")


cat("Current rent average : ")
cat(mean(rent, na.rm = TRUE))

cat("\n")
cat("\n")

cat("Previous rent average : ")
cat(mean(previousRent, na.rm = TRUE))









cat("\n")
cat("\n")

cat("////////////////////////QUESTION 6/////////////////////////")

cat("\n")
cat("\n")





}


plot(rent~townSize)
summary(lm(rent~townSize))

summary(lm(rent~previousRent))

0.96(previousRent) + 47.51




summary(lm(rent ~ previousRent + as.factor(dwellingType)))








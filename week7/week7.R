setwd("D://Year 2//Semester2//StatisticsAndProbability//week7")
dir() # check dir contents
customers = read.table("customer.txt", header = TRUE)

customers

mean(customers$q2_age)


1. What is the mean amount spend on fragrances?
mean(customers$q4_spend [customers$q3_goods==3], na.rm = TRUE)


2. What is the maximum amount spent by a male on jewellery?
max(customers$q4_spend [customers$q1_sex ==1 & customers$p3_goods ==2], na.rm = TRUE)


3. How many females over 50 bought electronics?
length(customers$q4_spend[customers$q3_goods == 1 & customers$q1_sex == 2 & customers$q2_age >50])


4. What was the minimum spend for males in their 40s?
min(customers$q4_spend[customers$q2_age >39 & customers$q2_age < 50 & customers$q1_sex == 1])


5. How many people considered value for money to be important but prompt delivery not?
length(customers$q11_rateValue == 2 & customers$q11_rateDeliver == 1)


6. What was the maximum spend of customers who either bought electronics, or used a credit card to pay
for their purchases or both?
max(customers$q4_spend [customers$q3_goods == 1 | customers$q6_paymode == 1])	


7. Produce separate histograms for spend broken down by levels of gender, and by goods bought.

goods = table(customers$q3_goods)
goodsTotal = sum(goods)
names(goods) <- c("elec", "jewl", "frag")
barplot(goods +goodsTotal, main = "Goods sold (% freq)")


genders = table(customers$q1_sex)
totalGenders = sum(genders)
names(genders ) <- c("Male", "Female")
barplot(genders + totalGenders , main = "Genders vs spent") 
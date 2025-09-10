#Marketing Analytics: Project #2
#Christina Brown
#June 7, 2024

## Load the necessary libraries.
library(conjoint) #Conjoint analysis
library(fpc) #Conjoint Analysis Scatterplot
library(broom) #Conjoint Analysis Scatterplot (in color)
library(readxl) #Reads and uploads Excel spreadsheets to R
library(conflicted) #Corrects the tidyverse dev() error
library(plyr) #Splits, apply, and combine data
library(cluster)
library(tidyverse) #Data manipulation
library(tidyr) #Data manipulation
library(dplyr) #Data manipulation
library(ggplot2) #Data visualizations in R

library(arules) #association rules infrastructure
library(arulesViz) #association rules visualizations
library(knitr) #Dynamic Report generation in R
library(lubridate) #Dates and times tool
library(Matrix)
library(RColorBrewer) #Market Basket Analysis visualizations

##Load the Big Basket dataset into R.
big_basket <-read_excel("BIG BASKET DATA - IMB575-XLS-ENG_2.xls", sheet = 2)
big_basket
str(big_basket)

#Remove the -SKU variable.
#smart_basket <- select(big_basket, -SKU)
#summary(smart_basket)

#Missing Data: No missing or Null Values -Thank GOD! 
missing_data <-sapply(big_basket, function(x){sum(is.na(x))})
missing_data

# Market Basket Analysis Transformation
#Objective: Convert data into transaction formats so that the proper MBA analysis can be made.

#Question 2: Identify the top 10 items that customers are purchasing at Bigbasket.

#Step 1: Generate 2D table matrix on valid member/customer and SKU number. 
smart_basket <- table(big_basket$Order, big_basket$SKU)
str(smart_basket)

#Step 2: Convert table matrix to a dataframe.

smart_basket <-as.data.frame.matrix(smart_basket)
str(smart_basket)

#Step 3a: Convert dataframe to a matrix.
smart_basket_matrix <-as.matrix(smart_basket)
smart_basket_matrix

#Step 3b: Lists the SKU number with multiple items in the same invoice. (array = format -arr.ind = TRUE)
#smart_basket.duplicate.sameInvoice <- which((smart_basket[,] >1 | smart_basket[,] < 0),arr.ind = TRUE)
#smart_basket.duplicate.sameInvoice

##Step 3c: Lists the SKU number for multiple items in the same invoice which has non-binary values in the matrix.
#Top 10 entries from the matrix
#smart_basket.duplicate.sameInvoice[1:5,]

#Step 3d: Identify the transactions with multiple counts
#length(which((smart_basket_matrix[,]>1), arr.ind = TRUE)) # 16656 transactions with SKU count greater than 1.

#length(which((smart_basket_matrix[,] < 0), arr.ind = TRUE)) # 0 transactions with SKU count less than 0. No bad data.

#Step 4: Force non-binary values to be binary prior to type-conversion step.
smart_basket_matrix[which(smart_basket_matrix[,] > 1 | smart_basket_matrix[,])]

#Step 4b: Replace SKUs with description + deal with duplicates
descriptions = unique(big_basket[, c("SKU", "Description")])
descriptions = na.omit(descriptions) #Removes rows with NA values
description_map = setNames(descriptions$Description, descriptions$SKU)
colnames(smart_basket_matrix) = description_map[colnames(smart_basket_matrix)]

#Handle duplication descriptions
unique_descriptions <- unique(colnames(smart_basket_matrix))
uniqiue_descriptions <- unique_descriptions[!is.na(unique_descriptions)] #Remove null values

for (desc in unique_descriptions) {
  if (sum(colnames(smart_basket_matrix) == desc) > 1) {
    indices = which(colnames(smart_basket_matrix) == desc)
    for (i in 2:length(indices)) {
      colnames(smart_basket_matrix)[indices[i]] = paste(desc, i, sep = "")
    }
  }
}

#Step 5: Develop transaction matrix.
smart_basket.trans <- as(smart_basket_matrix, "transactions")
smart_basket.trans

#Summary of Transaction file
summary(smart_basket.trans)

#Step 6: Create Plot Item Frequency Plot for the top 10 items
smart_basket_plot <- itemFrequencyPlot(smart_basket.trans, topN = 10, type = 
                                         "absolute", col= brewer.pal(8, 'Pastel2'), 
                                          main = "Big Basket Product Frequency Plot")

#Top 10 Items
#1. Other Vegetables4
#2. Root Vegetables8
#3. Gould & Cucumber2
#4. Other Vegetables2
#5. Banana2
#6. Bean2
#7. Other Vegetables
#8. Beans
#9. Banana
#10. Root Vegetables5

#Question 3: Analyze the current basket of customer upon checkout and come up with a list of recommended products based 
#on the customers previous purchase baskets under the "Did you Forget" feature.

#A.) Indicate the top 10 rules or top 10 product recommendations (you can decide why they are they the top 10 recommendations).

#Step 1: Define general association rules using the apriori() function.

rules.retail <- apriori(smart_basket_matrix, parameter = list(supp = 0.005, conf = 0.60, target = "rules"))

rules.retail2 <- apriori(smart_basket_matrix, parameter = list(supp = 0.03, conf = 0.3, target = "rules"))


#0.01, 0.50 >>> good alternative. 
#0.005, 0.75>>> better alternative
#0.005, 0.65 >>>> best alternative. ****
#0.005, 0.60 >>>>> The Infinity Stones *****

#Step 2: List the top 10 rules sorted on lift.
assoc.rules.retail <- inspect(head(sort(rules.retail,by = "lift"),30))
assoc.rules.retail

assoc.rules.retail2 <- inspect(head(sort(rules.retail2,by = "coverage"),30))
assoc.rules.retail2

#Step 3: Visualization of Association Rules
smart_basket.head20 <- head(sort(rules.retail, by = "lift", 30))
plot(smart_basket.head20, method = "graph")

#Step 4: Graph Plots become complex as no. of rules increase so visualize less rules.
subRules <- rules.retail[quality(rules.retail)$confidence>0.4]

#Step 5: Lets select 10 rule from subRules with highest confidence
top10subRules <- head(subRules, n = 20, by = 'confidence')

plot(top10subRules, method = "graph", engine = "htmlwidget")

#B) Are any of these interesting to you (something that you had not expected or is different from what you expected or did not know)?
#C.) Indicate 2 interesting unexpected rules and why you think they are interesting. 
#D.) Discuss how "Smart Basket" feature can be presented to the customer. 

#Strategic Marketing Analytics
#Assignment 2
#Christina Brown, Tarek El Amine, Will Salvi


#load all required packages
library(arules)
library(dplyr)
library(reshape2)
library(Matrix)
library(stringr)
library(stringdist)
library(ggplot2)
library(readxl)


#read the data file
basket <- read_xls("BIG BASKET DATA - IMB575-XLS-ENG_2.xls", sheet = 2, col_names = TRUE)

str(basket)

anyNA(basket)


#convert data into order format
order <- table(basket$Order, basket$SKU)
str(order)

order <- as.data.frame.matrix(order)

#convert df to matrix
ordermatrix <- as.matrix(order)

#Prior to type-converting the matrix to a transaction type, the following step will force non-binary values to 1
ordermatrix[which(ordermatrix[,] > 1 | ordermatrix[,] < 0)] <- 1
#force them to 1 - That means, flag SKUs in transactions as bought by customer 

# Step Mapping: Replace SKUs with description + deal with duplicates
sku_disc = unique(basket[, c("SKU", "Description")])
sku_disc = na.omit(sku_disc)  # Remove rows with NA values
sku_disc_map = setNames(sku_disc$Description, sku_disc$SKU)
colnames(ordermatrix) = sku_disc_map[colnames(ordermatrix)]

# Handle duplicate descriptions
unique_desc = unique(colnames(ordermatrix))
unique_desc = unique_desc[!is.na(unique_desc)]  # Remove NA values

for (desc in unique_desc) {
  if (sum(colnames(ordermatrix) == desc) > 1) {
    indices = which(colnames(ordermatrix) == desc)
    for (i in 2:length(indices)) {  # Start from 2 to avoid renaming the first occurrence
      colnames(ordermatrix)[indices[i]] = paste(desc, i, sep = "")
    }
  }
}

#Develop transaction matrix

retail.trans <- as(ordermatrix,"transactions")

retail.trans
summary(retail.trans) #summary of transaction file

library(quantmod)
library(stringr)
library(zoo)
library(dplyr)

# Read the input file
df1 <- read.csv("./2025-first-qrtr-copy.txt", header = FALSE, stringsAsFactors = FALSE)

# Convert the single column dataframe to a vector
data_vector <- df1$V1

# Create a matrix by transposing every 5 rows into one row with 5 columns
data_matrix <- matrix(data_vector, ncol = 5, byrow = TRUE)

# Convert the matrix to a dataframe
df2 <- as.data.frame(data_matrix)
write.csv(df2, "2025-transposed.txt")
print(df2)

### ### ### ### ### 
# statistical significance of trial data

local({
  
  data <- matrix(c(3, 76 - 3, 1, 49 - 1), 
               nrow = 2, 
               byrow = TRUE)

# Add row and column names (optional, for readability)
rownames(data) <- c("Intervention", "Control")
colnames(data) <- c("Uptake_Yes", "Uptake_No")

# Print the table
print(data)

# Run Fisher's Exact Test
result <- fisher.test(data)

# Show the result
print(result)
  
})
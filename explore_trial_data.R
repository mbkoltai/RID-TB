### ### ### ### ### 
# statistical significance of trial data

local({
  
  data <- matrix(c(3,76-3,1,49-1),
               nrow=2, 
               byrow=T)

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

### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### ### 
# explore data

source("functions.R")

l_RIDTB <- list()

# load all files
files <- list.files("data/Dx/Data/final_data/", pattern = "\\.dta$", full.names=T)

# Read each file into a list, using the file name (without extension) as the list element name
l_RIDTB <- with(
  list(files = list.files("data/Dx/Data/final_data/", pattern = "\\.dta$", full.names = TRUE)),
  setNames(
    lapply(files, function(f) {
      df <- read_dta(f) %>% as_factor() %>% 
        select(where(~ !all(is.na(.))))   # remove columns that are all NA
      df}),
    file_path_sans_ext(basename(files))
  )
)

names(l_RIDTB) 

# l_RIDTB$LTBITesting <- read_dta("data/Dx/Data/final_data/LTBITesting.dta")

# LTBITesting has dates and outcomes of test
View(l_RIDTB$LTBITesting %>% filter(if_any(contains("time"), ~ nchar(.) > 0)))

###
# Day23Visit

lapply(
  colnames(l_RIDTB$Day23Visit),
  function(x) {
    tbl <- as.data.frame(table(l_RIDTB$Day23Visit[[x]], useNA = "ifany"))
    colnames(tbl) <- c("Value", "Freq")
    tbl$Variable <- x
    tbl   } ) %>% bind_rows()


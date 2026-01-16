

five_week_dat <- read_excel("D:/Dashboard for Bulletin Webpage/PHEM_data/PHEM Weekly Data as of  November 24, 2025.xlsx" )

five_week_clean_dat <- five_week_dat %>% 
  clean_names() 

week46_dat <- five_week_clean_dat %>% 
  filter(epi_week == max(epi_week,na.rm = TRUE))


# # Exporting to Excel Files (XLSX):
write.xlsx(week46_dat, file = "PHEM Weekly Data for Week 46,2025_WHO.xlsx")

# Data exploration
dim(week45_dat) # Returns the dimensions (rows, columns)

str(week45_dat) # Shows the structure, including variable types and a sample of values.

#  Summarizing Data:
summary(week45_dat)

# Shows the frequency of each unique value in a categorical column.
table(week45_dat$region)

# Calculate number of columns in a dataset
ncol(week45_dat)

# Number of missing values
colSums(is.na(week45_dat))

# It can also be written like:-
sapply(week45_dat, function(y) sum(is.na(y)))

# Number of missing values in a single variable
sum(is.na(week45_dat$zone))

# Apply anyNA() to each column and get the names of columns where it's TRUE
names(which(sapply(week45_dat, anyNA)))


# Gather all columns except the column state
my_data45 <- gather(week45_dat,
                   key = "Regions",
                   value = "cases",
                )
my_data45


# Find rows that contain at least one NA
week45_dat[!complete.cases(week45_dat), ]

rowSums(is.na(week45_dat))

colMeans(is.na(df)) > 0.5 # would find columns with more than 50% missing values.

miss_case_summary(week45_dat)


miss_var_summary(week45_dat)

gg_miss_var(week45_dat)


names(week45_dat)[colSums(is.na(week45_dat)) == nrow(week45_dat)]



# Find columns with all missing values
all_na_cols <- names(week45_dat)[apply(is.na(week45_dat), 2, all)]

all_na_cols


# How do we start looking at missing data?

vis_dat(airquality)

vis_miss(airquality)



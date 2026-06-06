# Group 14
# ANALYSIS OF RAIL DEMAND DATA FOR LONDON – 2023 AUTUMN DAY
# London Transport for London (TfL) Coursework
#
# Project Leads:
#   Coursework Lead: 37613839 | Project Plan: 36657662 | Slide Lead: 37661647
#   Analysts: 37594826, 37613839, 28434226, 36243132
#
# Objectives:
#   1. Data Cleaning & Feature Engineering
#   2. Exploratory Analysis & Visualisation
#   3. Principal Component Analysis (PCA)
#   4. Regression Modelling (station entries/exits, link loads)
#   5. Classification Models (zone, day, time-of-day)
#   6. Association Rule Mining (station & link level)


#install required packages
if (!require("pacman")) install.packages("pacman")
pacman::p_load(
  tidyverse, readxl, dplyr, stringr, writexl, data.table, stringi, caret, factoextra,
  rpart,  rpart.plot,  randomForest,  pROC,  ggplot2,  tidyr, nnet, arules, arulesViz, mltools )


#setwd("your path")
#setwd("D:\\Personal\\UK university - Academic\\Semester1\\Data mining & analytics\\group coursework - 14")

############# TASK 1 – DATA CLEANING & FEATURE ENGINEERING ################

# Step 1: Load daily TfL datasets (Mon–Sun), skipping cover sheets and tagging day codes

load_daily_transport_data <- function(file_path, day_code) {
  sheets <- excel_sheets(file_path)
  # drop any "cover" sheet variant
  sheets <- sheets[!grepl("cover", tolower(trimws(sheets)))]
  
  data_list <- lapply(sheets, function(sh) {
    df <- read_excel(file_path, sheet = sh, skip = 2)
    df$Day <- day_code
    df <- df[, c("Day", setdiff(names(df), "Day"))]
    df
  })
  
  names(data_list) <- sheets
  data_list
}

friday_data   <- load_daily_transport_data("NBT23FRI_outputs.xlsx", "fri")
monday_data   <- load_daily_transport_data("NBT23MON_outputs.xlsx", "mon")
saturday_data <- load_daily_transport_data("NBT23SAT_outputs.xlsx", "sat")
sunday_data   <- load_daily_transport_data("NBT23SUN_outputs.xlsx", "sun")
mid_week_data <- load_daily_transport_data("NBT23TWT_outputs.xlsx", "twt")

daily_datasets <- list(
  FRI = friday_data,
  MON = monday_data,
  TWT = mid_week_data,
  SAT = saturday_data,
  SUN = sunday_data
)

## Step 2: MERGE DATASETS BY SHEETS

all_sheet_types <- unique(unlist(lapply(daily_datasets, names)))
combined_sheets <- list()

for (sheet in all_sheet_types) {
  sheet_data_list <- lapply(daily_datasets, function(ds) ds[[sheet]])
  sheet_data_list <- sheet_data_list[!sapply(sheet_data_list, is.null)]
  combined_sheets[[sheet]] <- bind_rows(sheet_data_list)
}

## Step 3: Remove rows with missing or empty values across all non-day columns

combined_sheets_cleaned <- lapply(combined_sheets, function(df) {
  if (ncol(df) <= 1) return(df)
  non_day <- df[, -1]
  is_missing <- is.na(non_day) | non_day == "" | trimws(as.character(non_day)) == ""
  df[!apply(is_missing, 1, all), ]
})

## Step 4: DUPLICATES

deduped_sheets <- lapply(combined_sheets_cleaned, function(df) {
  df[!duplicated(df), ]
})

## Step 5: TEXT & SPECIAL CHARACTERS

normalize_text_basic <- function(df) {
  df[] <- lapply(df, function(col) {
    if (is.character(col)) str_to_lower(trimws(col)) else col
  })
  df
}

remove_special_characters <- function(df) {
  df[] <- lapply(df, function(x) {
    if (is.character(x)) {
      x <- stringi::stri_trans_general(x, "Latin-ASCII")
      x <- gsub("[\t\r\n]", "", x)
      x <- gsub("–", "-", x)
      x <- trimws(x)
    }
    x
  })
  df
}

cleaned_text_sheets <- lapply(deduped_sheets, normalize_text_basic)
cleaned_text_sheets <- lapply(cleaned_text_sheets, remove_special_characters)

## Step 6: DATATYPE VALIDATION

identify_mixed_datatypes <- function(df) {
  sapply(names(df), function(col) {
    classes <- unique(sapply(df[[col]], class))
    if (length(classes) > 1) paste(classes, collapse = "/") else NA
  })
}

mixed_datatype_list <- lapply(cleaned_text_sheets, identify_mixed_datatypes)
mixed_datatype_summary <- mixed_datatype_list %>%
  unlist() %>%
  .[!is.na(.)] %>%
  unique()
# inspect(mixed_datatype_summary) if needed

## Step 7: Standardise column names across sheets, preserving key identifiers

all_column_names <- unlist(lapply(cleaned_text_sheets, colnames), use.names = FALSE)
duplicate_column_names <- names(table(all_column_names)[table(all_column_names) > 1])

preserve_column_names <- c(
  "Day", "NLC", "Complex NLC", "Complex_NLC", "Line", "Mode", "Movement", "Dir",
  "From NLC", "From ASC", "From Station",
  "To NLC", "To ASC", "To Station",
  "Link", "Order", "Platform",
  "Station_Flows_ID", "Station_Boarders_ID", "Station_Alighters_ID",
  "Fare Zone", "Fare_Zone", "Line Code", "Line Name",
  "From Node", "To Node"
)

transport_data_final <- lapply(names(cleaned_text_sheets), function(sheet_name) {
  df <- cleaned_text_sheets[[sheet_name]]
  cn <- colnames(df)
  
  new_cn <- ifelse(
    cn %in% duplicate_column_names & !(cn %in% preserve_column_names),
    paste(sheet_name, cn, sep = "_"),
    cn
  )
  colnames(df) <- str_replace_all(new_cn, " ", "_")
  df
})
names(transport_data_final) <- names(cleaned_text_sheets)

## Step 8: FLOW ID EXTRACTION

extract_flow_node_ids <- function(df) {
  if ("Station_Flows_ID" %in% names(df)) {
    nodes <- str_split_fixed(df$Station_Flows_ID, ">", 2)
    df$From_Platform_ID <- trimws(nodes[, 1])
    df$To_Platform_ID   <- trimws(nodes[, 2])
  }
  df
}

transport_data_final <- lapply(transport_data_final, extract_flow_node_ids)

## Step 9: TIMEBAND & SLICE VALIDATION

validate_timeband_calculations <- function(df) {
  # find any *_Total column
  total_cols <- grep("_Total$", names(df), value = TRUE)
  if (length(total_cols) == 0) return(df)
  
  for (total_col in total_cols) {
    prefix <- sub("_Total$", "", total_col)
    
    # Timeband check (Early, AM_Peak, Midday, PM_Peak, Evening, Late)
    tb_suffixes <- c("Early","AM_Peak","Midday","PM_Peak","Evening","Late")
    tb_cols <- paste0(prefix, "_", tb_suffixes)
    tb_cols <- tb_cols[tb_cols %in% names(df)]
    
    if (length(tb_cols) > 0) {
      tb_sum <- rowSums(df[, tb_cols, drop = FALSE], na.rm = TRUE)
      tb_err <- abs(tb_sum - df[[total_col]]) > 1
      attr(df, paste0(prefix, "_Timeband_Error_Count")) <- sum(tb_err, na.rm = TRUE)
    }
    
    # 15-min slice check
    slice_pattern <- paste0("^", prefix, "_[0-2][0-9][0-5][0-9]-[0-2][0-9][0-5][0-9]$")
    slice_cols <- grep(slice_pattern, names(df), value = TRUE)
    
    if (length(slice_cols) > 0) {
      slice_sum <- rowSums(df[, slice_cols, drop = FALSE], na.rm = TRUE)
      slice_err <- abs(slice_sum - df[[total_col]]) > 1
      attr(df, paste0(prefix, "_Slice_Error_Count")) <- sum(slice_err, na.rm = TRUE)
    }
  }
  
  df
}

transport_data_final <- lapply(transport_data_final, validate_timeband_calculations)

timeband_validation_errors <- sapply(transport_data_final, function(df) {
  attrs <- attributes(df)
  err_attrs <- attrs[grep("_Error_Count$", names(attrs))]
  if (length(err_attrs) == 0) return(0)
  sum(unlist(err_attrs))
})
# inspect(timeband_validation_errors) if needed

## Step 10: FARE ZONE VALUE HANDLING (DATE CORRUPTION, X/Y, CPC)

fix_fare_zone <- function(x) {
  x <- as.character(x)
  
  # if Excel treated "2/3" as date like "2025-03-02"
  is_date <- grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", x)
  x[is_date] <- sapply(x[is_date], function(z) {
    dt <- as.Date(z)
    m  <- as.numeric(format(dt, "%m"))
    d  <- as.numeric(format(dt, "%d"))
    paste0(m, "/", d)
  })
  
  # boundary zones like "2/3" -> 2.5
  replacements <- list(
    "1/2"="1.5","2/3"="2.5","3/4"="3.5",
    "4/5"="4.5","5/6"="5.5","6/7"="6.5"
  )
  for (r in names(replacements)) {
    x <- gsub(r, replacements[[r]], x, ignore.case = TRUE)
  }
  
  # CPC -> 13
  x <- gsub("cpc", "13", x, ignore.case = TRUE)
  
  suppressWarnings(as.numeric(x))
}

if ("Fare_Zone" %in% names(transport_data_final$Station_Entries)) {
  transport_data_final$Station_Entries$Fare_Zone <-
    fix_fare_zone(transport_data_final$Station_Entries$Fare_Zone)
}
if ("Fare_Zone" %in% names(transport_data_final$Station_Exits)) {
  transport_data_final$Station_Exits$Fare_Zone <-
    fix_fare_zone(transport_data_final$Station_Exits$Fare_Zone)
}

## Step 11: SAVE CLEANED MERGED WORKBOOK

write_xlsx(transport_data_final, path = "NBT23_Merged_Cleaned_Final.xlsx")

## Step 12: Engineer station-level features (e.g. peak-hour proportion, flow-entry ratio) for performance analysis

station_entries_raw <- transport_data_final$Station_Entries
station_exits_raw   <- transport_data_final$Station_Exits
station_flows_raw   <- transport_data_final$Station_Flows

# Entries
station_entries_prepared <- station_entries_raw %>%
  rename(
    Total_Entries        = Station_Entries_Total
  ) %>%
  mutate(
    NLC       = str_to_lower(NLC),
    Fare_Zone = as.numeric(Fare_Zone)
  )

# Exits
station_exits_prepared <- station_exits_raw %>%
  rename(
    Total_Exits = Station_Exits_Total
  ) %>%
  mutate(
    NLC = str_to_lower(NLC)
  ) %>%
  select(Day, NLC,
         Total_Exits,
         Station_Exits_Early,
         Station_Exits_AM_Peak,
         Station_Exits_Midday,
         Station_Exits_PM_Peak,
         Station_Exits_Evening,
         Station_Exits_Late)

# Flows
station_flows_prepared <- station_flows_raw %>%
  rename(
    Total_Flows  = Station_Flows_Total,
    Complex_NLC  = Complex_NLC
  ) %>%
  mutate(
    Complex_NLC = str_to_lower(Complex_NLC)
  ) %>%
  group_by(Day, Complex_NLC) %>%
  summarise(
    Total_Flow_Count  = sum(Total_Flows, na.rm = TRUE),
    Number_Flow_Types = n_distinct(Movement),
    .groups = "drop"
  )

# Station performance dataset
station_performance_dataset <- station_entries_prepared %>%
  left_join(station_exits_prepared, by = c("Day","NLC")) %>%
  left_join(station_flows_prepared, by = c("Day", "NLC" = "Complex_NLC")) %>%
  mutate(
    Early_Period   = Station_Entries_Early,
    AM_Peak_Period = Station_Entries_AM_Peak,
    Midday_Period  = Station_Entries_Midday,
    PM_Peak_Period = Station_Entries_PM_Peak,
    Evening_Period = Station_Entries_Evening,
    Late_Period    = Station_Entries_Late,
    Peak_Hours_Proportion = (AM_Peak_Period + PM_Peak_Period) / pmax(Total_Entries, 1),
    Flow_Entry_Ratio      = Total_Flow_Count / pmax(Total_Entries, 1),
    Midday_Entry_Proportion  = Midday_Period  / pmax(Total_Entries, 1),
    Evening_Entry_Proportion = Evening_Period / pmax(Total_Entries, 1)
  ) %>%
  mutate(across(
    where(is.numeric),
    ~ replace(., is.na(.) | is.infinite(.) | is.nan(.), 0)
  )) %>%
  mutate(
    Day = factor(Day, levels = c("mon","twt","fri","sat","sun"), ordered = TRUE)
  )

write_csv(station_performance_dataset, "station_performance_analysis.csv")

################ TASK 2 – VISUALISATION  ############

entries_raw  <- transport_data_final$Station_Entries
exits_raw    <- transport_data_final$Station_Exits
flows_raw    <- transport_data_final$Station_Flows
loads_raw    <- transport_data_final$Link_Loads
freq_raw     <- transport_data_final$Link_Frequencies


### 1. PRE-PROCESS STATION-LEVEL DATA (REMOVE MANY-TO-MANY ISSUE)

##  Aggregate entries by station 
entries_station <- entries_raw %>%
  group_by(NLC, Fare_Zone) %>%
  summarise(
    TotalEntries = sum(Station_Entries_Total, na.rm = TRUE),
    Early   = sum(Station_Entries_Early, na.rm = TRUE),
    AMPeak  = sum(Station_Entries_AM_Peak, na.rm = TRUE),
    Midday  = sum(Station_Entries_Midday, na.rm = TRUE),
    PMPeak  = sum(Station_Entries_PM_Peak, na.rm = TRUE),
    Evening = sum(Station_Entries_Evening, na.rm = TRUE),
    Late    = sum(Station_Entries_Late, na.rm = TRUE),
    .groups = "drop"
  )

##  Aggregate exits by station 
exits_station <- exits_raw %>%
  group_by(NLC) %>%
  summarise(
    TotalExits = sum(Station_Exits_Total, na.rm = TRUE),
    EarlyEx   = sum(Station_Exits_Early, na.rm = TRUE),
    AMPeakEx  = sum(Station_Exits_AM_Peak, na.rm = TRUE),
    MiddayEx  = sum(Station_Exits_Midday, na.rm = TRUE),
    PMPeakEx  = sum(Station_Exits_PM_Peak, na.rm = TRUE),
    EveningEx = sum(Station_Exits_Evening, na.rm = TRUE),
    LateEx    = sum(Station_Exits_Late, na.rm = TRUE),
    .groups = "drop"
  )

##  Merge entry and exit stations 
station_data <- entries_station %>%
  left_join(exits_station, by = "NLC") %>%
  mutate(
    NetFlow = TotalEntries - TotalExits,
    PM_AM_Diff = PMPeak - AMPeak
  )


### 2. Visualise distribution of entries and exits across stations using histograms and scatter plots

## Total Entries Distribution
ggplot(station_data, aes(TotalEntries)) +
  geom_histogram(bins = 40, fill = "skyblue", color = "black") +
  labs(title = "Distribution of Total Station Entries",
       x = "Total Entries", y = "Count of Stations")

## Total Exits Distribution
ggplot(station_data, aes(TotalExits)) +
  geom_histogram(bins = 40, fill = "orange", color = "black") +
  labs(title = "Distribution of Total Station Exits",
       x = "Total Exits", y = "Count of Stations")

## Entries vs Exits Scatter
ggplot(station_data, aes(TotalEntries, TotalExits)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm") +
  labs(title = "Station Entries vs Exits",
       x = "Entries", y = "Exits")


### 3. Compare station demand across fare zones using boxplots                            

## Entries by Fare Zone
ggplot(station_data, aes(factor(Fare_Zone), TotalEntries)) +
  geom_boxplot(fill = "lightgreen") +
  labs(title = "Entries by Fare Zone",
       x = "Fare Zone", y = "Total Entries")

## Exits by Fare Zone
ggplot(station_data, aes(factor(Fare_Zone), TotalExits)) +
  geom_boxplot(fill = "pink") +
  labs(title = "Exits by Fare Zone",
       x = "Fare Zone", y = "Total Exits")


### 4. TIME-OF-DAY PATTERNS                           

## Entries: AM Peak vs PM Peak
ggplot(station_data, aes(AMPeak, PMPeak)) +
  geom_point(alpha = 0.6, color = "purple") +
  geom_smooth(method = "lm") +
  labs(title = "AM Peak vs PM Peak Entries",
       x = "AM Peak Entries", y = "PM Peak Entries")

## PM-AM difference distribution
ggplot(station_data, aes(PM_AM_Diff)) +
  geom_histogram(bins = 30, fill = "gold", color = "black") +
  labs(title = "Distribution of PM–AM Entry Differences",
       x = "PM – AM", y = "Number of Stations")


### 5. NETWORK-LEVEL LOAD ANALYSIS (LINK LOADS)       

## Summary of link loads (total column confirmed from your output)
ggplot(loads_raw, aes(Link_Loads_Total)) +
  geom_histogram(fill = "lightblue", color = "black", bins = 50) +
  labs(title = "Distribution of Link Load Totals",
       x = "Total Link Load", y = "Count")

## Link Load Density Plot
ggplot(loads_raw, aes(Link_Loads_Total)) +
  geom_density(fill = "red", alpha = 0.4) +
  labs(title = "Density of Link Loads",
       x = "Load", y = "Density")


### 6. LINK FREQUENCY ANALYSIS                        

ggplot(freq_raw, aes(Link_Frequencies_Total)) +
  geom_histogram(bins = 40, fill = "cyan", color = "black") +
  labs(title = "Distribution of Link Frequencies",
       x = "Link Frequency", y = "Count")


### 7. CORRELATION HEATMAP (STATION LEVEL)            

numeric_station_cols <- station_data %>%
  select_if(is.numeric)

corr_matrix <- round(cor(numeric_station_cols, use = "pairwise.complete.obs"), 2)

corr_df <- as.data.frame(as.table(corr_matrix))

ggplot(corr_df, aes(Var1, Var2, fill = Freq)) +
  geom_tile() +
  scale_fill_gradient2(low = "blue", high = "red", mid = "white", midpoint = 0) +
  theme(axis.text.x = element_text(angle = 90)) +
  labs(title = "Correlation Heatmap – Station-Level Metrics",
       x = "", y = "")


### 8. TOP 30 STATIONS

top_entries <- station_data %>%
  top_n(30, TotalEntries)

ggplot(top_entries, aes(reorder(NLC, TotalEntries), TotalEntries)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(title = "Top 30 Stations by Entries",
       x = "Station", y = "Total Entries")

merged_file <- "NBT23_Merged_Cleaned_Final.xlsx"  #utilized in subsequent tasks

######################## TASK 3 - PCA ######################
#### 1 - Importing data ####
# Importing Link_Loads sheet from merged data set
lloads <- read_excel(merged_file, 
                     sheet = "Link_Loads", range = "L1:DJ6031")
colnames(lloads) <- gsub("Link_Loads_","",colnames(lloads)) # removing Link_Loads_ from the column names
lloads <- as.matrix(scale(lloads)) # normalize the data

#### 2 - Perform manual PCA on link load data using correlation matrix and eigen decomposition #######
lloads_ccm <- cor(lloads) # Calculate the correlation coefficient matrix (CCM)
lloads_ev <- eigen(lloads_ccm) # calculate eigenvalues and eigenvectors for the CCM
lloads_eva <- lloads_ev$values # extracting eigenvalues
lloads_pro_var <- lloads_eva/sum(lloads_eva) # calculate the variance proportion
lloads_cumu_pro <- cumsum(lloads_pro_var) # calculate cumulative variance contribution

# Generate scree plot
plot(lloads_eva,type="b",cex=2,cex.lab=2,cex.axis=2,
     lty=2, lwd=2,
     xlab = "PC number", ylab = "Eigenvalues")
# Generate plot of cumulative variance contribution rates
plot(lloads_cumu_pro,type="b",cex=2,cex.lab=2,cex.axis=2,
     lty=2, lwd=2,
     xlab = "PC number", ylab = "cum. var. cont." )


#### 3 - Using PCA custom functions of Link Loads Data ####
lloads_prin.out <- princomp(lloads,cor=T) # calculate principle components of lloads data
summary(lloads_prin.out, loadings = T) # print summary of principle components along with loadings

lloads_prin.out$loadings[,1:4] # print of the loadings for the first 4 principle components

fviz_eig(lloads_prin.out) # scree plot with percentage of variance explained by each PC
eig_val <- get_eigenvalue(lloads_prin.out) # Extracting eigenvalue and variance from PCA
eig_val

fviz_contrib(lloads_prin.out, choice = "var", axes =1, top =10) # plot of top 10 variable contributing to PC1
fviz_contrib(lloads_prin.out, choice = "var", axes =2, top =10) # plot of top 10 variable contributing to PC2
fviz_contrib(lloads_prin.out, choice = "var", axes =3, top =10) # plot of top 10 variable contributing to PC3

#### 4 - PCA on combined timeband variables to identify dominant patterns in daily demand ####
lloads_red_pca <- princomp(lloads[,1:7],cor=T) # PCA for the combined time slots (total, early, AM peak, etc)
summary(lloads_red_pca, loadings = T)
fviz_eig(lloads_red_pca) # scree plot with percentage of variance explained by each PC
eig_val2 <- get_eigenvalue(lloads_red_pca) # Extracting eigenvalue and variance from PCA
eig_val2

fviz_contrib(lloads_red_pca, choice = "var", axes =1, top =10) # plot of top 10 variable contributing to PC1
fviz_contrib(lloads_red_pca, choice = "var", axes =2, top =10) # plot of top 10 variable contributing to PC2
fviz_contrib(lloads_red_pca, choice = "var", axes =3, top =10) # plot of top 10 variable contributing to PC3


#### 5 - PCA of other data sheets ####
# Loading link frequencies data
lfreq <- read_excel(merged_file, 
                    sheet = "Link_Frequencies", range = "L1:DJ6021")
colnames(lfreq) <- gsub("Link_Frequencies_","",colnames(lfreq)) # removing Link_Frequencies_ from the column names
lfreq<- as.matrix(scale(lfreq)) # normalize the data
# PCA
lfreq_prin.out <- princomp(lfreq,cor=T) # calculate principle components of lfreq data
eig_val3 <- get_eigenvalue(lfreq_prin.out) # Extracting eigenvalue and variance from PCA
eig_val3

fviz_contrib(lfreq_prin.out, choice = "var", axes =1, top =10) # plot of top 10 variable contributing to PC1
fviz_contrib(lfreq_prin.out, choice = "var", axes =2, top =10) # plot of top 10 variable contributing to PC2
fviz_contrib(lfreq_prin.out, choice = "var", axes =3, top =10) # plot of top 10 variable contributing to PC3

# PCA not possible on line boarders data as more variables than observations
# loading station flows data #
sflows <- read_excel(merged_file, 
                     sheet = "Station_Flows", range = "M1:DK26056")
colnames(sflows) <- gsub("Station_Flows_","",colnames(sflows)) # removing Station_Flows_ from the column names
sflows <- as.matrix(scale(sflows)) # normalize the data
# PCA
sflows_prin.out <- prcomp(sflows, center = TRUE, scale. = TRUE) # calculate principle components of sflows data
eig_val4 <- get_eigenvalue(sflows_prin.out) # Extracting eigenvalue and variance from PCA
eig_val4

fviz_contrib(sflows_prin.out, choice = "var", axes =1, top =10) # plot of top 10 variable contributing to PC1
fviz_contrib(sflows_prin.out, choice = "var", axes =2, top =10) # plot of top 10 variable contributing to PC2
fviz_contrib(sflows_prin.out, choice = "var", axes =3, top =10) # plot of top 10 variable contributing to PC3

# loading station entries data #
sent <- read_excel(merged_file, sheet = "Station_Entries", 
                   range = "F1:DD2356")
colnames(sent) <- gsub("Station_Entries_","",colnames(sent)) # removing Station_Entries_ from the column names
sent <- as.matrix(scale(sent)) # normalize the data
# PCA
sent_prin.out <- princomp(sent,cor=T) # calculate principle components of sent data
eig_val5 <- get_eigenvalue(sent_prin.out) # Extracting eigenvalue and variance from PCA
eig_val5

fviz_contrib(sent_prin.out, choice = "var", axes =1, top =10) # plot of top 10 variable contributing to PC1
fviz_contrib(sent_prin.out, choice = "var", axes =2, top =10) # plot of top 10 variable contributing to PC2
fviz_contrib(sent_prin.out, choice = "var", axes =3, top =10) # plot of top 10 variable contributing to PC3

# loading station exits data #
sexit <- read_excel(merged_file, 
                    sheet = "Station_Exits", range = "F1:DD2356")
colnames(sexit) <- gsub("Station_Exits_","",colnames(sexit)) # removing Station_Exits_ from the column names
sexit <- as.matrix(scale(sexit)) # normalize the data
# PCA
sexit_prin.out <- princomp(sexit,cor=T) # calculate principle components of sexit data
eig_val5 <- get_eigenvalue(sexit_prin.out) # Extracting eigenvalue and variance from PCA
eig_val5

fviz_contrib(sexit_prin.out, choice = "var", axes =1, top =10) # plot of top 10 variable contributing to PC1
fviz_contrib(sexit_prin.out, choice = "var", axes =2, top =10) # plot of top 10 variable contributing to PC2
fviz_contrib(sexit_prin.out, choice = "var", axes =3, top =10) # plot of top 10 variable contributing to PC3

# loading station boarders data #
sboard <- read_excel(merged_file, 
                     sheet = "Station_Boarders", range = "J1:DH5831")
colnames(sboard) <- gsub("Station_Boarders_","",colnames(sboard)) # removing Station_Boarders_ from the column names
sboard <- as.matrix(scale(sboard)) # normalize the data
# PCA
sboard_prin.out <- princomp(sboard,cor=T) # calculate principle components of sboard data
eig_val6 <- get_eigenvalue(sboard_prin.out) # Extracting eigenvalue and variance from PCA
eig_val6

fviz_contrib(sboard_prin.out, choice = "var", axes =1, top =10) # plot of top 10 variable contributing to PC1
fviz_contrib(sboard_prin.out, choice = "var", axes =2, top =10) # plot of top 10 variable contributing to PC2
fviz_contrib(sboard_prin.out, choice = "var", axes =3, top =10) # plot of top 10 variable contributing to PC3

# loading station alighters data #
salight <- read_excel(merged_file, 
                      sheet = "Station_Alighters", range = "J1:DH5831")
colnames(salight) <- gsub("Station_Alighters_","",colnames(salight)) # removing Station_Alighters from the column names
salight<- as.matrix(scale(salight)) # normalize the data
# PCA
salight_prin.out <- princomp(salight,cor=T) # calculate principle components of salight data
eig_val7 <- get_eigenvalue(salight_prin.out) # Extracting eigenvalue and variance from PCA
eig_val7

fviz_contrib(salight_prin.out, choice = "var", axes =1, top =10) # plot of top 10 variable contributing to PC1
fviz_contrib(salight_prin.out, choice = "var", axes =2, top =10) # plot of top 10 variable contributing to PC2
fviz_contrib(salight_prin.out, choice = "var", axes =3, top =10) # plot of top 10 variable contributing to PC3

#### 6a - PCA used WITH Regression ####

# Use first 3 Principle Components(PCs) from Station Entries PCA for regression
stations_pca_model <- as.data.frame(sent_prin.out$scores[, 1:3])

# Add target variable (Total entries from original Station_Entries sheet)
entries_meta <- read_excel(merged_file, sheet = "Station_Entries", range = "A1:L2356") %>%
  select(Total = Station_Entries_Total)
stations_pca_model$Target <- entries_meta$Total

set.seed(123)
idx <- createDataPartition(stations_pca_model$Target, p = 0.8, list = FALSE)
train_pca <- stations_pca_model[idx, ]
test_pca  <- stations_pca_model[-idx, ]

# PCA Regression
pca_reg <- lm(Target ~ ., data = train_pca)
summary(pca_reg)

# Test R²
pred <- predict(pca_reg, test_pca)
pca_R2 <- cor(pred, test_pca$Target)^2
cat("PCA Regression R²:", pca_R2, "\n")

#### 6b - PCA used WITH Classification ####
# Use PCA-transformed features to classify station fare zones via multinomial logistic regression

# Use first 5 PCs from Station Entries PCA to classify Fare Zone
pc_df <- as.data.frame(sent_prin.out$scores[, 1:5])

entries_meta2 <- read_excel(merged_file, sheet = "Station_Entries", range = "A1:L2356") %>%
  select(Fare_Zone) %>%
  mutate(Fare_Zone = as.factor(Fare_Zone))
pc_df$Fare_Zone <- entries_meta2$Fare_Zone

set.seed(123)
idx_cls <- createDataPartition(pc_df$Fare_Zone, p = 0.8, list = FALSE)
train_pc <- pc_df[idx_cls, ]
test_pc  <- pc_df[-idx_cls, ]

# Multinomial logistic regression on PCs
pc_zone_LR <- nnet::multinom(Fare_Zone ~ ., data = train_pc, trace = FALSE)
summary(pc_zone_LR)

# Predictions and confusion matrix
pred_pc <- predict(pc_zone_LR, newdata = test_pc)
confusionMatrix(pred_pc, test_pc$Fare_Zone)

acc <- mean(pred_pc == test_pc$Fare_Zone)
cat("PCA Classification Accuracy (Fare Zone):", acc, "\n")


################ TASK 4 - REGRESSION MODELLING ##################

## LOAD DATA
#  Station Entries 
entries <- read_excel(merged_file, sheet = "Station_Entries", 
                      range = "A1:L2356", 
                      col_types = c("text","text","text","text","text",
                                    "numeric","numeric","numeric","numeric",
                                    "numeric","numeric","numeric"))

#  Station Exits 
exits <- read_excel(merged_file, sheet = "Station_Exits", 
                    range = "A1:L2356", 
                    col_types = c("text","text","text","text","text",
                                  "numeric","numeric","numeric","numeric",
                                  "numeric","numeric","numeric"))

#  Number of Lines per Station 
links <- read_excel(merged_file, sheet = "Link_Frequencies", 
                    range = "G1:G1205")

entries$links <- 0
exits$links <- 0

for(e in 1:length(entries$Station_Entries_ASC)){
  entries$links[e] <- length(which(links$From_ASC == entries$Station_Entries_ASC[e]))
  exits$links[e] <- length(which(links$From_ASC == exits$Station_Exits_ASC[e]))
}

plot(entries)

plot(exits)

# Prepare Data
entries2 <- entries %>% select(Fare_Zone, Station_Entries_Total, Day, links) %>% drop_na()
exits2   <- exits   %>% select(Fare_Zone, Station_Exits_Total, Day, links) %>% drop_na()

########### Regression: Station Entries
# Build linear regression model to predict station entries using fare zone, day, and line count
set.seed(67)
train_idx <- createDataPartition(entries2$Station_Entries_Total, p = 0.8, list = FALSE)
train_data <- entries2[train_idx,]
test_data  <- entries2[-train_idx,]

mod_entries <- lm(Station_Entries_Total ~ ., data = train_data)
summary(mod_entries)

pred_entries <- predict(mod_entries, test_data)
R2_entries   <- cor(pred_entries, test_data$Station_Entries_Total)^2
RMSE_entries <- sqrt(mean((pred_entries - test_data$Station_Entries_Total)^2))
cat("Test R² for Station Entries:", R2_entries, "\n")
cat("Test RMSE for Station Entries:", RMSE_entries, "\n")

######### Regression: Station Exits
set.seed(67)
train_idx2 <- createDataPartition(exits2$Station_Exits_Total, p = 0.8, list = FALSE)
train_data2 <- exits2[train_idx2,]
test_data2  <- exits2[-train_idx2,]

mod_exits <- lm(Station_Exits_Total ~ ., data = train_data2)
summary(mod_exits)

pred_exits <- predict(mod_exits, test_data2)
R2_exits   <- cor(pred_exits, test_data2$Station_Exits_Total)^2
RMSE_exits <- sqrt(mean((pred_exits - test_data2$Station_Exits_Total)^2))
cat("Test R² for Station Exits:", R2_exits, "\n")
cat("Test RMSE for Station Exits:", RMSE_exits, "\n")

######### Regression: Link Loads
# Predict link-level passenger loads using station characteristics and day-of-week
link <- read_excel(merged_file, sheet = "Link_Loads", 
                   range = "A1:R6031", 
                   col_types = c("text","text","text","text","text","text",
                                 "text","text","text","text","text",
                                 "numeric","numeric","numeric","numeric",
                                 "numeric","numeric","numeric"))

# Add columns for fare zone and number of lines at both stations on each link
link$from_fare_zone <- 0
link$to_fare_zone   <- 0
link$from_links     <- 0
link$to_links       <- 0

for(e in 1:(length(link$Link))){
  link$from_fare_zone[e] <- entries$Fare_Zone[which(entries$Station_Entries_ASC 
                                                    == link$From_ASC[e])[1]]
  link$to_fare_zone[e]   <- entries$Fare_Zone[which(entries$Station_Entries_ASC 
                                                    == link$To_ASC[e])[1]]
  link$from_links[e]     <- length(which(links$From_ASC == link$From_ASC[e]))
  link$to_links[e]       <- length(which(links$From_ASC == link$To_ASC[e]))
}

link2_total <- link %>% 
  select(Day, Link_Loads_Total, from_fare_zone, to_fare_zone, from_links, to_links) %>% 
  drop_na()

plot(link2_total)

set.seed(67)
my_p <- 0.8

training.samples <- createDataPartition(1:length(link2_total$Day), p = my_p, 
                                        list = FALSE, group=1)
train_data <- link2_total[training.samples,]
test_data  <- link2_total[-training.samples,]

# Regression model predicting passenger loads
mod_full <- lm(formula = Link_Loads_Total ~ ., data = train_data)
summary(mod_full)

# Evaluate on test set
pred_link <- predict(mod_full, test_data)
R2_link   <- cor(pred_link, test_data$Link_Loads_Total)^2
RMSE_link <- sqrt(mean((pred_link - test_data$Link_Loads_Total)^2))
cat("Test R² for Link Loads:", R2_link, "\n")
cat("Test RMSE for Link Loads:", RMSE_link, "\n")

################### TASK 5 - CLASSIFICATION ####################

## 1 - Zone as class

#loading data and transforming into data set for analysis

exits <- read_excel(merged_file, 
                    sheet = "Station_Exits", range = "A1:L2356", 
                    col_types = c("text", "text", "text", 
                                  "text", "text", "numeric", "numeric", 
                                  "numeric", "numeric", "numeric", 
                                  "numeric", "numeric"))

entries <- read_excel(merged_file, 
                      sheet = "Station_Entries", range = "A1:L2356", 
                      col_types = c("text", "text", "text", 
                                    "text", "text", "numeric", "numeric", 
                                    "numeric", "numeric", "numeric", 
                                    "numeric", "numeric"))

zone_info <- merge(entries, exits) 

zone_info <- zone_info[!zone_info$Station_Entries_Total == 0, ] 

zone_info <- select(zone_info, c(Fare_Zone, Station_Entries_Total, Station_Exits_Total)) 

zone_info$Fare_Zone <- as.factor(zone_info$Fare_Zone)

#data visualisations 
ggplot(zone_info) +
  geom_boxplot(aes(x = Fare_Zone, y = Station_Entries_Total))

ggplot(zone_info) +
  geom_boxplot(aes(x = Fare_Zone, y = Station_Exits_Total))

ggplot(zone_info) + 
  geom_point(aes(x=Station_Entries_Total, y = Station_Exits_Total, color=Fare_Zone)) 

#create training and testing data sets
set.seed(123)
training.samples <- createDataPartition(zone_info$Fare_Zone, p=0.8, list=FALSE)
trainset <- zone_info[training.samples,]
testset  <- zone_info[-training.samples,]

### MULTINOMIAL LOGISTIC REGRESSION
zone_LR_multi <- multinom(Fare_Zone ~ Station_Entries_Total + Station_Exits_Total, data=trainset)
summary(zone_LR_multi)

pred_class  <- predict(zone_LR_multi, newdata=testset)
pred_probs  <- predict(zone_LR_multi, newdata=testset, type="prob")

cm_zone_LR <- confusionMatrix(pred_class, testset$Fare_Zone)
print(cm_zone_LR)

### ID3 DECISION TREE
zone_DecisionTree_ID3 <- rpart(Fare_Zone~., data=trainset,
                               method='class', parms=list(split='information'))

rpart.plot(zone_DecisionTree_ID3, type=4, extra=101, nn=TRUE)

pred_id3       <- predict(zone_DecisionTree_ID3, testset[,1:3], type="class")
pred_probs_ID3 <- predict(zone_DecisionTree_ID3, testset, type="prob")

cm_zone_ID3 <- confusionMatrix(pred_id3, testset$Fare_Zone)
print(cm_zone_ID3)

### CART DECISION TREE
zone_DecisionTree_CART <- rpart(Fare_Zone~., data=trainset,
                                method='class', parms=list(split='gini'))

rpart.plot(zone_DecisionTree_CART, type=4, extra=101, nn=TRUE)

pred_cart       <- predict(zone_DecisionTree_CART, testset[,1:3], type="class")
pred_probs_CART <- predict(zone_DecisionTree_CART, testset, type="prob")

cm_zone_CART <- confusionMatrix(pred_cart, testset$Fare_Zone)
print(cm_zone_CART)

### RANDOM FOREST
set.seed(125)
zone_RandomForest <- randomForest(Fare_Zone~., data=trainset,
                                  ntree=800, mtry=2, importance=TRUE)

plot(zone_RandomForest)
varImpPlot(zone_RandomForest)

pred_rf       <- predict(zone_RandomForest, newdata=testset[,1:3])
pred_probs_RF <- predict(zone_RandomForest, newdata=testset, type="prob")

cm_zone_RF <- confusionMatrix(pred_rf, testset$Fare_Zone)
print(cm_zone_RF)

### MULTICLASS ROC (ONE-VS-REST)
pROC_obj_zone_LR   <- multiclass.roc(testset$Fare_Zone, pred_probs)
pROC_obj_zone_ID3  <- multiclass.roc(testset$Fare_Zone, pred_probs_ID3)
pROC_obj_zone_CART <- multiclass.roc(testset$Fare_Zone, pred_probs_CART)
pROC_obj_zone_RF   <- multiclass.roc(testset$Fare_Zone, pred_probs_RF)

# extract representative ROC curve
roc_LR   <- pROC_obj_zone_LR$rocs[[1]][[1]]
roc_ID3  <- pROC_obj_zone_ID3$rocs[[1]][[1]]
roc_CART <- pROC_obj_zone_CART$rocs[[1]][[1]]
roc_RF   <- pROC_obj_zone_RF$rocs[[1]][[1]]

g <- ggroc(list(roc_RF, roc_LR, roc_ID3, roc_CART))

g + ggtitle("Comparing ROC Curves (One-vs-Rest Example)") +
  geom_segment(aes(x=1, xend=0, y=0, yend=1),
               color="grey", linetype="dashed") +
  scale_colour_discrete(name = "Method",
                        labels=c("Random Forest","Logistic Regression",
                                 "ID3","CART"))


## TASK 2 – DAY AS CLASS

day_data <- read_excel(merged_file, 
                       sheet = "Link_Loads", range = "A1:R6031", 
                       col_types = c("text", "text", "text", 
                                     "text", "numeric", "numeric", "text","text",
                                     "numeric", "text", "text", "numeric", 
                                     "numeric", "numeric", "numeric", 
                                     "numeric", "numeric", "numeric"))

day_data <- select(day_data, c(Day, Link_Loads_Total, Link_Loads_Early, 
                               Link_Loads_AM_Peak, Link_Loads_Midday, 
                               Link_Loads_PM_Peak, Link_Loads_Evening,
                               Link_Loads_Late))

day_data$Day <- as.factor(day_data$Day)

# plots
ggplot(day_data) +
  geom_boxplot(aes(x = Day, y = Link_Loads_AM_Peak))

ggplot(day_data) +
  geom_boxplot(aes(x = Day, y = Link_Loads_PM_Peak))

ggplot(day_data) + 
  geom_point(aes(x=Link_Loads_PM_Peak, y = Link_Loads_AM_Peak, color=Day))

set.seed(123)
day_training.samples <- createDataPartition(day_data$Day, p=0.8, list=FALSE)
day_trainset <- day_data[day_training.samples,]
day_testset  <- day_data[-day_training.samples,]

### MULTINOMIAL LOGISTIC REGRESSION
day_LR <- multinom(Day~., data=day_trainset)
summary(day_LR)

pred_day_lr       <- predict(day_LR, day_testset)
pred_probs_day_lr <- predict(day_LR, day_testset, type="prob")

cm_day_LR <- confusionMatrix(pred_day_lr, day_testset$Day)
print(cm_day_LR)

### ID3
day_DecisionTree_ID3 <- rpart(Day~., data=day_trainset,
                              method='class', parms=list(split='information'))

rpart.plot(day_DecisionTree_ID3, type=4, extra=101, nn=TRUE)

pred_day_id3       <- predict(day_DecisionTree_ID3, day_testset[,1:8], type="class")
pred_probs_day_id3 <- predict(day_DecisionTree_ID3, day_testset, type="prob")

cm_day_ID3 <- confusionMatrix(pred_day_id3, day_testset$Day)
print(cm_day_ID3)

### CART
day_DecisionTree_CART <- rpart(Day~., data=day_trainset,
                               method='class', parms=list(split='gini'))

rpart.plot(day_DecisionTree_CART, type=4, extra=101, nn=TRUE)

pred_day_cart       <- predict(day_DecisionTree_CART, day_testset[,1:8], type="class")
pred_probs_day_cart <- predict(day_DecisionTree_CART, day_testset, type="prob")

cm_day_CART <- confusionMatrix(pred_day_cart, day_testset$Day)
print(cm_day_CART)

### RANDOM FOREST
set.seed(125)
day_RandomForest <- randomForest(Day~., data=day_trainset,
                                 ntree=800, mtry=2, importance=TRUE)

plot(day_RandomForest)
varImpPlot(day_RandomForest)

pred_day_rf       <- predict(day_RandomForest, day_testset[,1:8])
pred_probs_day_rf <- predict(day_RandomForest, day_testset, type="prob")

cm_day_RF <- confusionMatrix(pred_day_rf, day_testset$Day)
print(cm_day_RF)

### MULTICLASS ROC
pROC_obj_day_LR   <- multiclass.roc(day_testset$Day, pred_probs_day_lr)
pROC_obj_day_ID3  <- multiclass.roc(day_testset$Day, pred_probs_day_id3)
pROC_obj_day_CART <- multiclass.roc(day_testset$Day, pred_probs_day_cart)
pROC_obj_day_RF   <- multiclass.roc(day_testset$Day, pred_probs_day_rf)

roc_day_LR   <- pROC_obj_day_LR$rocs[[1]][[1]]
roc_day_ID3  <- pROC_obj_day_ID3$rocs[[1]][[1]]
roc_day_CART <- pROC_obj_day_CART$rocs[[1]][[1]]
roc_day_RF   <- pROC_obj_day_RF$rocs[[1]][[1]]

day_g <- ggroc(list(roc_day_RF, roc_day_LR, roc_day_ID3, roc_day_CART))

day_g + ggtitle("Comparing ROC Curves — Day Classification") +
  geom_segment(aes(x=1, xend=0, y=0, yend=1),
               color="grey", linetype="dashed") +
  scale_colour_discrete(name = "Method",
                        labels=c("Random Forest","Logistic Regression",
                                 "ID3","CART"))


#################### TASK 6 - ASSOCIATION #########################


########## Q1 - Station Level #############
### 1 — Import Station-Level Data

# Station Exits
exits <- read_excel(merged_file,
                    sheet="Station_Exits",
                    range="A1:L2356",
                    col_types=c("text","text","text","text","text",rep("numeric",7)))

exits <- exits %>% rename(
  day      = Day,
  NLC      = NLC,
  Station  = Station_Exits_Station,
  Zone     = Fare_Zone,
  Extotal  = Station_Exits_Total,
  Exearly  = Station_Exits_Early,
  ExAMpeak = Station_Exits_AM_Peak,
  Exmidday = Station_Exits_Midday,
  ExPMpeak = Station_Exits_PM_Peak,
  Exevening= Station_Exits_Evening,
  Exlate   = Station_Exits_Late
)

# Station Entries
entries <- read_excel(merged_file,
                      sheet="Station_Entries",
                      range="A1:L2356",
                      col_types=c("text","text","text","text","text",rep("numeric",7)))

entries <- entries %>% rename(
  day      = Day,
  NLC      = NLC,
  Station  = Station_Entries_Station,
  Zone     = Fare_Zone,
  Total    = Station_Entries_Total,
  Enearly  = Station_Entries_Early,
  EnAMpeak = Station_Entries_AM_Peak,
  Enmidday = Station_Entries_Midday,
  EnPMpeak = Station_Entries_PM_Peak,
  Enevening= Station_Entries_Evening,
  Enlate   = Station_Entries_Late
)

# Link Loads
lloads <- read_excel(merged_file, sheet="Link_Loads", range="A1:R6031") %>%
  rename(
    Link     = Link,
    day      = Day,
    line     = Line,
    dir      = Dir,
    from_ASC = From_ASC,
    from_NLC = From_NLC,
    to_ASC   = To_ASC,
    to_NLC   = To_NLC,
    Early    = Link_Loads_Early,
    AMpeak   = Link_Loads_AM_Peak,
    Midday   = Link_Loads_Midday,
    PMpeak   = Link_Loads_PM_Peak,
    Evening  = Link_Loads_Evening,
    Late     = Link_Loads_Late
  )

### 2 — Station Characteristics

stations <- lloads %>%
  select(NLC = from_NLC, line, from_station = from_ASC) %>%
  distinct() %>%
  group_by(from_station) %>%
  add_count(from_station) %>%
  ungroup() %>%
  select(NLC, `no of lines` = n) %>%
  distinct()

station2 <- entries %>% select(NLC, Zone) %>% distinct()

stations <- merge(stations, station2, by="NLC")

### 3 — Build Station-Level Rule Dataset

df <- entries %>% 
  select(Station, day, NLC, Zone, Enearly, EnAMpeak, Enmidday, EnPMpeak, Enevening, Enlate) %>%
  merge(exits %>% select(NLC, day, Exearly, ExAMpeak, Exmidday, ExPMpeak, Exevening, Exlate),
        by=c("NLC","day")) %>%
  merge(stations[,c("NLC","no of lines")], by="NLC")

### 4 — EXPLORATORY HISTOGRAMS + STATS
# Boxplots
ggplot(data = entries) + geom_boxplot(aes(x=day,y=Enearly))
ggplot(data = entries) + geom_boxplot(aes(x=day,y=Enmidday))
ggplot(data = entries) + geom_point(aes(x=EnAMpeak, y=EnPMpeak, shape=day, color=day))

# Histograms for Station data
hist(entries$Total, breaks=1000, xlab="Entries Total")
hist(entries$Enearly, breaks=100, xlab="Early Entries")
hist(entries$EnAMpeak, breaks=100, xlab="AM Peak Entries")
hist(entries$Enmidday, breaks=100, xlab="Midday Entries")
hist(entries$EnPMpeak, breaks=100, xlab="PM Peak Entries")
hist(entries$Enevening, breaks=100, xlab="Evening Entries")
hist(entries$Enlate, breaks=100, xlab="Late Entries")

# Entry summary
all_entries <- entries %>% 
  select(day, Total, Enearly, EnAMpeak, Enmidday, EnPMpeak, Enevening, Enlate)
summary(all_entries)

entrystats <- all_entries %>% group_by(day) %>% summarise_all(mean)
print(entrystats)

entryquan1 <- quantile(unlist(entrystats[3:8]), probs=c(0.25,0.5,0.75), na.rm=TRUE)
entryquan2 <- quantile(unlist(entrystats[3:8]), probs=c(0.33,0.66), na.rm=TRUE)

print(entryquan1)
print(entryquan2)

# Exit summary
all_exits <- exits %>% 
  select(day, Extotal, Exearly, ExAMpeak, Exmidday, ExPMpeak, Exevening, Exlate)
summary(all_exits)

exitstats <- all_exits %>% group_by(day) %>% summarise_all(mean)
print(exitstats)

exitquan1 <- quantile(unlist(exitstats[3:8]), probs=c(0.25,0.5,0.75), na.rm=TRUE)
exitquan2 <- quantile(unlist(exitstats[3:8]), probs=c(0.33,0.66), na.rm=TRUE)

print(exitquan1)
print(exitquan2)

### 5 — Apply Low/Med/High Thresholds

df <- df %>%
  mutate(across(5:16, ~ case_when(
    . <= 800 ~ "low",
    . <= 2100 ~ "med",
    TRUE ~ "high"
  )))

### 6 — Data Prep for Station-Level Association Rules

df <- df %>% mutate(`no of lines` = paste(`no of lines`, "lines"))
df <- df %>% select(-NLC, -Station)
df <- df %>% mutate_if(is.character, as.factor)

trans <- transactions(df)

### 7 — Item Frequency
inspect(trans[1:3])
itemFrequency(trans)

itemFrequencyPlot(trans, topN=10, col="orange", type="relative")
itemFrequencyPlot(trans, topN=10, type="absolute")
itemFrequencyPlot(trans, support=0.1, type="relative")
itemFrequencyPlot(trans, support=0.2, type="relative")
itemFrequencyPlot(trans, support=0.3, type="relative")
itemFrequencyPlot(trans, support=0.4, type="relative")
itemFrequencyPlot(trans, support=0.5, type="relative")
itemFrequencyPlot(trans, support=0.6, type="relative")
itemFrequencyPlot(trans, support=0.7, type="relative")
itemFrequencyPlot(trans, support=0.8, type="relative")


### 8 — Station-Level Association Rules

rules1 <- apriori(trans, parameter=list(supp=0.4, conf=0.4))
rules2 <- apriori(trans, parameter=list(supp=0.8, conf=0.4))
rules3 <- apriori(trans, parameter=list(supp=0.6, conf=0.4))
rules4 <- apriori(trans, parameter=list(supp=0.7, conf=0.4))
rules5 <- apriori(trans, parameter=list(supp=0.7, conf=0.95))
rules6 <- apriori(trans, parameter=list(supp=0.8, conf=0.9))

inspect(rules5)
inspect(rules4)

rules5_lift <- sort(rules5, by="lift", decreasing=TRUE)
inspect(rules5_lift)

rules5_conf <- sort(rules5, by="conf", decreasing=TRUE)
inspect(rules5_conf)

# safe plotting
if (length(rules5_lift) > 0) {
  plot(rules5_lift[1:min(9,length(rules5_lift))], method="graph", shading="confidence")
  plot(rules5_lift[1:min(9,length(rules5_lift))], method="grouped")
}

if (length(rules6) > 0) {
  plot(rules6, method="graph", shading="confidence")
  plot(rules6, method="grouped")
}

### 9 — Special Rules: AM Peak + Zone 1 (kept!)

rules_high_entry <- apriori(
  trans,
  parameter=list(supp=0.1, conf=0.6),
  appearance=list(lhs="EnAMpeak=high", default="rhs")
)

rules_high_entry <- sort(rules_high_entry, by="lift")
inspect(rules_high_entry)

plot(rules_high_entry[1:min(4,length(rules_high_entry))], method="graph", shading="confidence")
plot(rules_high_entry[1:min(4,length(rules_high_entry))], method="graph", engine="igraph")

rules_Z1 <- apriori(
  trans,
  parameter=list(supp=0.1, conf=0.6),
  appearance=list(lhs="Zone=1", default="rhs")
)

rules_Z1 <- sort(rules_Z1, by="lift")
inspect(rules_Z1[1:min(3,length(rules_Z1))])

plot(rules_Z1[1:min(3,length(rules_Z1))], method="graph", shading="confidence")
plot(rules_Z1[1:min(3,length(rules_Z1))], method="graph", engine="igraph")

######### Q2: LINK-LEVEL ###########

#### 1 - Import data ####
lloads <- read_excel(merged_file,
                     sheet = "Link_Loads", range = "A1:R6031")

entries_zone <- read_excel(merged_file,
                           sheet = "Station_Entries", range = "A1:L2356",
                           col_types = c("text","text","text","text","text", rep("numeric", 7))) %>%
  select("NLC" = "NLC",
         "Zone" = "Fare_Zone") %>%
  distinct()

#### 2 - Build station characteristics (no. of lines + zone) ####
stations <- lloads %>%
  select("NLC" = "From_NLC",
         "line" = "Line",
         "from_station" = "From_Station") %>%
  distinct() %>%
  group_by(from_station) %>%
  add_count(from_station) %>%
  select(NLC, n, from_station) %>%
  distinct() %>%
  rename("no of lines" = "n")

stations <- stations[1:2] %>% distinct() %>% filter(!duplicated(NLC))
stations <- merge(stations, entries_zone, by = "NLC")  # NLC, no of lines, Zone

#### 3 - Create thresholds for H/M/L (link loads) ####
all_links <- lloads %>%
  select(
    Day,
    Link_Loads_Early,
    Link_Loads_AM_Peak,
    Link_Loads_Midday,
    Link_Loads_PM_Peak,
    Link_Loads_Evening,
    Link_Loads_Late
  )

linkstats <- all_links %>%
  group_by(Day) %>%
  summarise(across(everything(), ~ mean(., na.rm = TRUE)))

cuts    <- quantile(unlist(linkstats[, 2:7]), probs = c(0.33, 0.66), na.rm = TRUE)
link_lo <- as.numeric(cuts[1])   # low/med boundary
link_hi <- as.numeric(cuts[2])   # med/high boundary
data.frame(
  cut = c("low/med (33%)", "med/high (66%)"),
  value = c(link_lo, link_hi)
)
#### 4 - Assemble link-level table (one row = one link on one day) ####
linkdf <- lloads %>%
  select(
    Link     = "Link",
    day      = "Day",
    line     = "Line",
    dir      = "Dir",
    from_NLC = "From_NLC",
    to_NLC   = "To_NLC",
    Early    = "Link_Loads_Early",
    AMpeak   = "Link_Loads_AM_Peak",
    Midday   = "Link_Loads_Midday",
    PMpeak   = "Link_Loads_PM_Peak",
    Evening  = "Link_Loads_Evening",
    Late     = "Link_Loads_Late"
  ) %>%
  left_join(stations, by = c("from_NLC" = "NLC")) %>%
  rename(From_lines = `no of lines`, From_zone = Zone) %>%
  left_join(stations, by = c("to_NLC"   = "NLC")) %>%
  rename(To_lines   = `no of lines`, To_zone   = Zone)
head(linkdf, 8)

#### 5 - Tag H/M/L labels using the thresholds ####
linkdf <- linkdf %>%
  mutate(
    Early_traf   = case_when(Early  <= link_lo ~ "low",
                             Early  <= link_hi ~ "med",
                             TRUE              ~ "high"),
    AM_traf      = case_when(AMpeak <= link_lo ~ "low",
                             AMpeak <= link_hi ~ "med",
                             TRUE              ~ "high"),
    Midday_traf  = case_when(Midday <= link_lo ~ "low",
                             Midday <= link_hi ~ "med",
                             TRUE              ~ "high"),
    PM_traf      = case_when(PMpeak <= link_lo ~ "low",
                             PMpeak <= link_hi ~ "med",
                             TRUE              ~ "high"),
    Evening_traf = case_when(Evening<= link_lo ~ "low",
                             Evening<= link_hi ~ "med",
                             TRUE              ~ "high"),
    Late_traf    = case_when(Late   <= link_lo ~ "low",
                             Late   <= link_hi ~ "med",
                             TRUE              ~ "high")
  )

#### 6 - Explicit one-hot encoding (0/1 matrix -> transactions) ####
prep <- linkdf %>%
  transmute(
    day,
    line          = paste("line", line),
    dir           = paste("dir", dir),
    From_zone     = paste("From_zone", From_zone),
    To_zone       = paste("To_zone",   To_zone),
    From_lines    = paste("From_lines", From_lines),
    To_lines      = paste("To_lines",   To_lines),
    Early_traf    = paste("Early_traf",    Early_traf),
    AM_traf       = paste("AM_traf",       AM_traf),
    Midday_traf   = paste("Midday_traf",   Midday_traf),
    PM_traf       = paste("PM_traf",       PM_traf),
    Evening_traf  = paste("Evening_traf",  Evening_traf),
    Late_traf     = paste("Late_traf",     Late_traf)
  )

prep[]   <- lapply(prep, as.factor)
ohe_link <- one_hot(as.data.table(prep), sparsifyNAs = FALSE)
trans_link <- as(as.matrix(ohe_link > 0), "transactions")

# Optional: quick item frequency view
itemFrequencyPlot(trans_link, topN = 10, type = "relative",
                  main = "Top-10 Relative Item Frequency (Links)")

#### 7 - Mine association rules ####
link_rules <- apriori(
  trans_link,
  parameter = list(supp = 0.05, conf = 0.60, minlen = 2)
)
summary(link_rules)

# SAFE PLOTTING HELPERS (avoid 'Viewport has zero dimension(s)')

plot(head(sort(link_rules, by = "lift"), 20),
     method = "graph", shading = "confidence")
plot(head(sort(link_rules, by = "lift"), 20),
     method = "grouped")


safe_plot_grouped <- function(rules, n = 20, file = NULL) {
  if (length(rules) == 0) { message("No rules to plot."); return(invisible(NULL)) }
  topN <- head(sort(rules, by = "lift"), min(n, length(rules)))
  if (length(topN) == 0) { message("Empty after sorting."); return(invisible(NULL)) }
  if (!is.null(file)) png(file, width = 1200, height = 900, res = 150)
  try(grid.newpage(), silent = TRUE)
  plot(topN, method = "grouped")
  if (!is.null(file)) dev.off()
}

safe_plot_graph <- function(rules, n = 20, file = NULL) {
  if (length(rules) == 0) { message("No rules to plot."); return(invisible(NULL)) }
  topN <- head(sort(rules, by = "lift"), min(n, length(rules)))
  if (length(topN) == 0) { message("Empty after sorting."); return(invisible(NULL)) }
  if (!is.null(file)) png(file, width = 1200, height = 900, res = 150)
  try(grid.newpage(), silent = TRUE)
  plot(topN, method = "graph", shading = "confidence")
  if (!is.null(file)) dev.off()
}

# ---- Use safe plotting (screen) ----
safe_plot_grouped(link_rules, n = 20)
safe_plot_graph(link_rules, n = 20)

# 7b - Sensitivity check: alternative supp/conf combos
rules_s10c60 <- apriori(trans_link, parameter = list(supp = 0.10, conf = 0.60, minlen = 2))
rules_s05c80 <- apriori(trans_link, parameter = list(supp = 0.05, conf = 0.80, minlen = 2))

sapply(list(s10c60 = rules_s10c60, s05c80 = rules_s05c80), length)

# Inspect Top-10 by lift for both settings
inspect(head(sort(rules_s10c60, by = "lift"), 10))
inspect(head(sort(rules_s05c80, by = "lift"), 10))

# 7c - Business focus: RHS contains "PM_traf high"
link_rules_pm_high <- subset(link_rules, rhs %pin% "PM_traf high")
inspect(head(sort(link_rules_pm_high, by = "lift"), 20))

# Optional: file output using the same safe helpers
# safe_plot_grouped(link_rules, n = 20, file = "rules_grouped.png")
# safe_plot_graph(link_rules,   n = 20, file = "rules_graph.png")

# Optional: export results
top10_df <- as(head(sort(link_rules_pm_high, by = "lift"), 10), "data.frame")
# write.csv(top10_df, "outputs/link_top10_rules.csv", row.names = FALSE)
# write.csv(as.matrix(ohe_link)[1:100, 1:50], "outputs/link_onehot_sample.csv", row.names = FALSE)

### HISTOGRAMS  FOR LINK LEVEL ###
hist(lloads$Link_Loads_Early,   breaks=100, main="Link Loads – Early",   xlab="volume")
hist(lloads$Link_Loads_AM_Peak,  breaks=100, main="Link Loads – AM Peak", xlab="volume")
hist(lloads$Link_Loads_Midday,  breaks=100, main="Link Loads – Midday",  xlab="volume")
hist(lloads$Link_Loads_PM_Peak,  breaks=100, main="Link Loads – PM Peak", xlab="volume")
hist(lloads$Link_Loads_Evening, breaks=100, main="Link Loads – Evening", xlab="volume")
hist(lloads$Link_Loads_Late,    breaks=100, main="Link Loads – Late",    xlab="volume")
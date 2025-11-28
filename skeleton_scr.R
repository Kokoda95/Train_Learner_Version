###############################################
# TRAINING SCRIPT: TPR ANALYSIS WORKFLOW
# Skeleton version for learners
###############################################


###############################################
# 1. Load Required Packages
###############################################

# library(____)
# library(____)



###############################################
# 2. load package function : calculate_tpr_adm1()
# - Checks required columns
# - Groups by date + adm1
# - Calculates TPR
###############################################
calculate_tpr_adm1 <-
  function(df) {
    required_cols <- c("date", "adm1", "tested", "confirmed")
    missing_cols <- setdiff(required_cols, names(df))
    if (length(missing_cols) > 0) {
      stop("Missing required columns: ", paste(missing_cols, collapse = ", "))
    }
    
    df %>%
      group_by(date, adm1) %>%
      summarise(
        total_tested = sum(tested, na.rm = TRUE),
        total_confirmed = sum(confirmed, na.rm = TRUE),
        tpr = if_else(total_tested > 0, total_confirmed / total_tested, NA_real_),
        .groups = "drop"
      )
  }




#try and use our data to check  tpr
routine_data <- read_csv("routine1.csv") %>% calculate_tpr_adm1() 


###############################################
# 3. Define Function: convert_names()
# - Renames user-provided columns
# - Converts types (numeric + date)
###############################################

convert_names <- function(df,
                          date_col,
                          adm1_col,
                          tested_col,
                          confirmed_col) {

  # # Rename columns
  #  df <- df %>%
  #    rename(
  #      date = {{ ____ }},
  #      adm1 = {{ ____ }},
  #      tested = {{ ____ }},
  #      confirmed = {{ ____ }}
  #    ) %>%
  # # Convert to numeric
  #    mutate(
  #      tested = ____(tested),
  #      confirmed = _____(confirmed)
  #    )
  # 
  # # Convert date to the right format
  #  if (!inherits(df$date, "____")) {
  #    df <- df %>%
  #      mutate(date = my(date))
  #  }
  # 
  # return(____)
}



###############################################
# 4. Exercise 1:
# Convert names → calculate TPR
###############################################

# dataset %>%
#   convert_names(
#     date_col = ____,
#     adm1_col = ____,
#     tested_col = ____,
#     confirmed_col = ____
#   ) %>%
#   calculate_tpr_adm1()



###############################################
# 5. Exercise 2:
# Repeat with a second dataset
###############################################

# dataset2 <- read_csv("____")

# dataset2 %>%
#   convert_names(
#     date_col = ____,
#     adm1_col = ____,
#     tested_col = ____,
#     confirmed_col = ____
#   ) %>%
#   calculate_tpr_adm1()

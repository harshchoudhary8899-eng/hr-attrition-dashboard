# Load and clean the HR data. No rows are dropped.
load_hr <- function(path = "data/HRDataset_v14.csv") {
  d <- read.csv(path, stringsAsFactors = FALSE, strip.white = TRUE,
                fileEncoding = "UTF-8-BOM")
  d$Department <- trimws(d$Department)
  d$HispanicLatino <- ifelse(tolower(trimws(d$HispanicLatino)) == "yes", "Yes", "No")

  hired <- as.Date(d$DateofHire, "%m/%d/%Y")
  left  <- as.Date(d$DateofTermination, "%m/%d/%Y")
  # Current staff are measured up to the latest date seen in the data
  cutoff <- max(c(left, as.Date(d$LastPerformanceReview_Date, "%m/%d/%Y")), na.rm = TRUE)
  end <- left
  end[is.na(end)] <- cutoff
  d$TenureYears <- as.numeric(end - hired) / 365.25   # for survival analysis only

  d$Attrition <- factor(ifelse(d$Termd == 1, "Yes", "No"), levels = c("No", "Yes"))
  d
}

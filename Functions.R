library(devtools)
library(dplyr)
library(reshape)
library(htmltools)
install_github("smallgrains-uiuc/ILWheatOVT")


#load in data to the workspace
data(WheatOVT25)


prepare_table <- function(raw_df = WheatOVT25, Region = 'South', smryType = 'Compact' ){

  # select region
    if(Region=='South'){
      df_region <- raw_df[which(!is.na(raw_df$SouthEntNo)),]
  }
  if(Region=='North'){
    df_region <- raw_df[which(!is.na(raw_df$NorthEntNo)),]
  }
  
  #Select summary type
  if(smryType == 'Compact' & Region == 'South'){
    targetStudies <- c('SouthRegionalAverage', 'ScabNursery', 'SouthPhenology')
    targetTraits <- c('Grain.Yield','Test.Weight', 'Scab.Category', 'Maturity.Date')
  }
  if(smryType == 'Compact' & Region == 'North'){
    targetStudies <- c('NorthRegionalAverage', 'ScabNursery', 'NorthPhenology')
    targetTraits <- c('Grain.Yield','Test.Weight', 'Scab.Category', 'Maturity.Date')
  }
    if(smryType == 'Detailed' & Region == 'South'){
    targetStudies <- c('SouthRegionalAverage', 'SouthPhenology', 'StPeter', 'Addieville', 'Elkville','ScabNursery', 'SBMVNursery')
    targetTraits <- unique(df_region$trait)
  }
  if(smryType == 'Detailed' & Region == 'North'){
    targetStudies <- c('NorthRegionalAverage', 'NorthPhenology', 'Urbana', 'Hampshire', 'Perry','ScabNursery', 'SBMVNursery')
    targetTraits <- unique(df_region$trait)
  }
  
  # filter by studies of interest
  OutputData_selected_S<- df_region[df_region$study %in% targetStudies, ]
  OutputData_selected_S.T<- OutputData_selected_S[OutputData_selected_S$trait %in% targetTraits, ]
  
  # Wide format
  df_wide <- cast(company + number ~ trait + study, value ='value', data = OutputData_selected_S.T)
  df_wide <- convert_table(df_wide)
  df_wide <- order_columns(df_wide, Region)
  
  df_wide
}

# convert all casted columns to numeric with 1 decimal place, except Scab.Resistance
convert_table <- function(df) {
  scab_col <- "Scab.Category_ScabNursery"
  jointing_col <- grep("Jointing.Category", names(df), value = TRUE)

  for (col in names(df)) {
    if (col %in% c("company", "number", scab_col, jointing_col)) next
    df[[col]] <- round(as.numeric(df[[col]]), 1)
  }

  df
}

order_columns <- function(df, region) {
  
  # Desired order
  study_order <- if (region == "South") {
    c("SouthPhenology","SouthRegionalAverage","StPeter","Addieville","Elkville",
      "ScabNursery","SBMVNursery")
  } else {
    c("NorthPhenology","NorthRegionalAverage","Urbana","Hampshire","Perry",
      "ScabNursery","SBMVNursery")
  }
  
  trait_order <- c(
    "Maturity.Date","Heading.Date","Jointing.Category",
    "Grain.Yield","Test.Weight","Plant.Height",
    "Scab.Category","Scab.Index","SBMV.Rating"
  )
  
  # Column rank
  col_priority <- function(colname) {
    parts <- strsplit(colname, "_")[[1]]
    s_rank <- match(parts[2], study_order, nomatch = length(study_order)+1)
    t_rank <- match(parts[1], trait_order, nomatch = length(trait_order)+1)
    s_rank * 10 + t_rank
  }
  
  priority_scores <- sapply(names(df)[-c(1:2)], col_priority)
  new_order <- c(names(df)[1:2], names(df)[-c(1:2)][order(priority_scores)])
  
  df[, new_order]
}

scab_res_level <- function(df) {
  if ("Scab.Category_ScabNursery" %in% colnames(df)) {
    df$Scab.Category_ScabNursery <- factor(
      df$Scab.Category_ScabNursery,
      levels = c("S", "MS", "M", "MR"),
      ordered = TRUE
    )
  }
  df
}

jointing_level <- function(df) {
  jtd_cols <- grep("^Jointing.Category_", names(df), value = TRUE)
  
  for (col in jtd_cols) {
    df[[col]] <- factor(
      df[[col]],
      levels = c("E", "M", "L"),
      ordered = TRUE
    )
  }
  df
}

normalize_maturity <- function(df) {
  is_maturity <- df$trait == "Maturity.Date"

  df$study[is_maturity] <- gsub("StPeter", "SouthPhenology", df$study[is_maturity])
  df$study[is_maturity] <- gsub("Urbana", "NorthPhenology", df$study[is_maturity])

  dates <- as.numeric(df$value[is_maturity])
  
  south_date <- is_maturity & df$study == "SouthPhenology"
  north_date <- is_maturity & df$study == "NorthPhenology"

  if(any(south_date, na.rm = TRUE)) {
    df$value[south_date] <- dates[south_date[is_maturity]] - min(dates[south_date[is_maturity]], na.rm = TRUE)
  }
  if(any(north_date, na.rm = TRUE)) {
    df$value[north_date] <- dates[north_date[is_maturity]] - min(dates[north_date[is_maturity]], na.rm = TRUE)
  }
  
  df
}

normalize_heading <- function(df) {
  is_heading <- df$trait == "Heading.Date"
  df$study[is_heading] <- gsub("Urbana", "NorthPhenology", df$study[is_heading])
  dates <- as.numeric(df$value[is_heading])
  north_date <- is_heading & df$study == "NorthPhenology"
  if(any(north_date, na.rm = TRUE)) {
    df$value[north_date] <- dates[north_date[is_heading]] - min(dates[north_date[is_heading]], na.rm = TRUE)
  }
  df
}

filter_by_trait_ranges <- function(df, region, y_range, md_range) {
  suf_avg <- if (region == "North") "NorthRegionalAverage" else "SouthRegionalAverage"
  suf_pheno <- if (region == "North") "NorthPhenology" else "SouthPhenology"
  
  traits_avg <- list(
    list(name = "Grain.Yield", range = y_range)
  )
  
  traits_pheno <- list(
    list(name = "Maturity.Date", range = md_range)
  )
  
  for (t in traits_avg) {
    col <- paste0(t$name, "_", suf_avg)
    if (col %in% names(df)) {
      col_data <- df[[col]]
      df <- df[col_data >= t$range[1] & col_data <= t$range[2], , drop = FALSE]
    }
  }
  
  for (t in traits_pheno) {
    col <- paste0(t$name, "_", suf_pheno)
    if (col %in% names(df)) {
      col_data <- df[[col]]
      df <- df[col_data >= t$range[1] & col_data <= t$range[2], , drop = FALSE]
    }
  }
  
  df
}

get_trait_ranges <- function(df, region) {
  suf_avg <- if (region == "North") "NorthRegionalAverage" else "SouthRegionalAverage"
  suf_pheno <- if (region == "North") "NorthPhenology" else "SouthPhenology"
  
  traits_avg <- "Grain.Yield"
  traits_pheno <- "Maturity.Date"
  
  output <- list()
  
  for (t in traits_avg) {
    col <- paste0(t, "_", suf_avg)
    if (col %in% names(df)) {
      col_data <- df[[col]]
      output[[t]] <- c(floor(min(col_data, na.rm = TRUE)),
                       ceiling(max(col_data, na.rm = TRUE)))
    } else {
      output[[t]] <- c(0, 0)
    }
  }
  
  for (t in traits_pheno) {
    col <- paste0(t, "_", suf_pheno)
    if (col %in% names(df)) {
      col_data <- df[[col]]
      output[[t]] <- c(floor(min(col_data, na.rm = TRUE)),
                       ceiling(max(col_data, na.rm = TRUE)))
    } else {
      output[[t]] <- c(0, 0)
    }
  }
  
  output
}

reset_sliders <- function(session, table_data_reactive, region) {
  df <- table_data_reactive()
  req(df)
  ranges <- get_trait_ranges(df, region)
  
  updateSliderInput(session, "y_range",
                    min = ranges$Grain.Yield[1],
                    max = ranges$Grain.Yield[2],
                    value = ranges$Grain.Yield)
  
  updateSliderInput(session, "md_range",
                    min = ranges$Maturity.Date[1],
                    max = ranges$Maturity.Date[2],
                    value = ranges$Maturity.Date)
}

make_tooltip_container <- function(df) {
  
  tooltip_rules <- list(
    MaturityHeading = list(
      pattern = "Maturity.Date|Heading.Date",
      text = "Days after the earliest variety.\n0 = earliest."
    ),
    Jointing = list(
      pattern = "Jointing.Category",
      text = "Jointing timing: Early (E), Medium (M), Late (L)."
    ),
    Scab = list(
      pattern = "Scab.Category",
      text = "FHB resistance: S, MS, M, MR."
    ),
    Index = list(
      pattern = "Index",
      text = "Disease severity index."
    ),
    Mosaic = list(
      pattern = "SBMV",
      text = "Performance under SBMV pressure."
    )
  )
  
  cols <- names(df)
  data_cols <- cols[!cols %in% c("company","number")]
  
  parsed <- do.call(rbind, strsplit(data_cols, "_"))
  trait <- parsed[,1]
  study <- parsed[,2]
  
  study_groups <- split(data_cols, study)
  
  format_study <- function(x) {
    x <- gsub("([a-z])([A-Z])", "\\1 \\2", x, perl = TRUE) # lowercase + space + word
    x <- gsub("([A-Z]+)([A-Z][a-z])", "\\1 \\2", x, perl = TRUE) # All caps + space + word
    x
  }
  format_trait <- function(x) gsub("\\.", "<br>", x)
  
  # Study header
  header_row1 <- list(
    tags$th("company", rowspan=2, style="text-align:center;"),
    tags$th("number",  rowspan=2, style="text-align:center;")
  )
  
  for (st in unique(study)) {
    n <- sum(study == st)
    study_label <- format_study(st)
    header_row1[[length(header_row1)+1]] <- tags$th(study_label, colspan=n, style="text-align:center; font-weight:700;")
  }
  
  # Trait header
  header_row2 <- lapply(seq_along(data_cols), function(i) {
    col <- data_cols[i]
    tips <- unlist(lapply(tooltip_rules, function(rule) {
      if (grepl(rule$pattern, col)) rule$text else NULL
    }))
    
    trait_label <- format_trait(trait[i])
    if (length(tips)) tags$th(HTML(trait_label), title=paste(tips,collapse="\n\n"))
    else tags$th(HTML(trait_label))
  })
  
  withTags(
    table(class="display",
          thead(
            tags$tr(header_row1),
            tags$tr(header_row2)
          )
    )
  )
}
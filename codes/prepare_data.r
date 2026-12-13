
suppressPackageStartupMessages({
    library(readxl)
    library(dplyr)
    library(stringr)
})

data <- read.csv("datasets/dataset.csv")

variables_catalog <- read_excel(
    path = "datasets/Stat Report - variables.xlsx",
    col_names = FALSE
)

variable_codes <- variables_catalog[[1]][!is.na(variables_catalog[[1]])]
descriptions <- variables_catalog[[2]][!is.na(variables_catalog[[1]])]

# Sanitize descriptions
descriptions <- descriptions |>
    str_to_lower() |>
    str_replace_all(pattern = " ", replacement = "_") |>
    str_replace_all(pattern = "\\/", replacement = "_or_") |>
    str_replace_all(pattern = "\\+", replacement = "plus") |>
    str_remove_all("[^a-z0-9_]")

# Rename variables
rename_map <- setNames(nm = descriptions, object = variable_codes)

data <- data |>
    rename(!!!rename_map)

# Convert eligible categorical variables into factors
for (i in seq_along(variable_codes)) {

    variable <- descriptions[i]
    original_variable <- variable_codes[i]

    start <- which(variables_catalog[[1]] == original_variable)

    if (i < length(variable_codes)) {
        end <- which(variables_catalog[[1]] == variable_codes[i + 1]) - 1
    } else {
        end <- nrow(variables_catalog)
    }

    codes <- variables_catalog[[3]][(start + 1):end]
    labels <- variables_catalog[[2]][(start + 1):end]

    valid <- !is.na(codes) & !is.na(labels)

    codes <- as.numeric(codes[valid])
    labels <- as.character(labels[valid])

    if (length(codes) == 0 || !variable %in% names(data)) {
        next
    }

    observed <- unique(data[[variable]][!is.na(data[[variable]])])

    if (all(observed %in% codes)) {
        data[[variable]] <- factor(
            data[[variable]],
            levels = codes,
            labels = labels
        )
    }
}

# Export prepared dataset
write.csv(
    data,
    "datasets/renamed_dataset.csv",
    row.names = FALSE
)
saveRDS(object = data, file = "datasets/renamed_dataset.rds")

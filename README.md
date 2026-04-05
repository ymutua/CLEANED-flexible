# CLEANED-flexible

Standalone run script for the [CLEANED](https://github.com/CIAT/cleaned) R package with support for user-defined livestock category names.

## Setup

```r
install.packages(c("jsonlite", "data.table", "plyr", "tidyverse", "openxlsx"))
```

## Usage

Edit `json_input_path` and `livestock_mapping_path` in `run_cleaned.R`, then:

```bash
Rscript run_cleaned.R
```

Results are saved to `output/cleaned_output.json` and `output/cleaned_output.xlsx`.

## Livestock name mapping

If your JSON uses non-standard livestock names, the script stops and lists the valid categories. Create a mapping CSV and point `livestock_mapping_path` to it:

```csv
user_name,canonical_name
My dairy cow,Cattle - Cows (improved)
My steers,Cattle - Steers/heifers (improved)
```

See `livestock_categories.csv` for all accepted categories.

## Testing the mapping

Three test scenarios using the included test files:

| Scenario | json_input_path | livestock_mapping_path |
|----------|----------------|----------------------|
| Canonical names | `dev_study_objects_Study_1.json` | `NULL` |
| Custom names, no mapping (shows error with valid categories) | `dev_study_objects_Study_1_custom.json` | `NULL` |
| Custom names with mapping | `dev_study_objects_Study_1_custom.json` | `livestock_mapping_custom.csv` |

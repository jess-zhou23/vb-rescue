# Virginia Beach Rescue Foundation | BLS Volunteer Planner

Developed by Biokind Analytics at the University of Virginia, Fall 2026.

## Project Overview

This dashboard was developed in collaboration with the Virginia Beach Rescue Foundation to support volunteer recruitment, retention, and operational planning. The primary objective of the project was to help VB Rescue evaluate strategies for sustainably increasing its active BLS volunteer membership to 320 providers.

The dashboard uses historical membership data to forecast future BLS membership and allows users to explore how changes in recruitment, training capacity, and volunteer conversion rates may affect progress toward their membership goal.

## Dashboard Features

The dashboard consists of four tabs:

- **Forecast:** Displays projected BLS membership under status quo and user-defined scenarios.
- **Latest trends:** Summarizes historical membership trends, current membership, recruitment funnel conversion rates, and volunteer losses throughout the pipeline.
- **Scenario Details:** Provides an explanation of the calculations, assumptions, and forecasting methods used in the dashboard.
- **Source Data:** Displays the dataset currently being used to generate forecasts.

Users can adjust the membership target, forecasting horizon, recruitment funnel conversion rates, annual application volume, academy capacity, seat utilization, and pipeline delay. The dashboard also supports CSV uploads and the export of forecast results.

## Getting Started

### Required Software

- R
- RStudio (recommended)

### Required R Packages

The following packages must be installed before running the application:

- shiny
- ggplot2
- dplyr
- tidyr
- lubridate
- DT
- plotly
- shinyWidgets

These packages can be installed by running:

`install.packages(c("shiny", "ggplot2", "dplyr", "tidyr", "lubridate", "DT", "plotly", "shinyWidgets"))`

### Running the Application Locally

1. Clone or download this repository.
2. Open the application R script in RStudio.
3. Ensure that `bls_2026.csv` is located in the same directory as the application script.
4. Install any missing packages.
5. Select **Run App** in RStudio.

The dashboard will open in a separate window or browser.

## Data Requirements

The dashboard accepts CSV files containing monthly BLS membership and recruitment data. The following columns are required:

| Column | Description |
|---|---|
| `date` | Reporting date |
| `bls_emts` | Number of active BLS providers |
| `new_bls` | Number of new BLS providers |
| `emt_students` | Number of EMT students |
| `ops_pending` | Number of individuals pending operational qualification |

Dates should be formatted as YYYY-MM-DD or MM/DD/YYYY. Each reporting date should appear only once, and membership counts should be nonnegative.

A CSV template is available for download directly within the dashboard.

### Updating the Data

To incorporate new monthly data, append the latest observations to the existing historical dataset and upload the updated CSV using the dashboard's upload feature.

Uploading a CSV replaces the dataset used during the current dashboard session but does not permanently modify the default dataset.

To permanently update the default dataset, replace `bls_2026.csv` in the application directory with the updated file. If the application is hosted online, redeploy the application with the updated dataset.

## Forecasting Methodology

### Status Quo Forecast

The dashboard provides two baseline forecasting methods:

- **Multiple Linear Regression:** Estimates BLS membership using time, EMT student counts, and the number of individuals pending operational qualification. Future values of the latter two predictors are held constant at their most recently observed values.
- **Endpoint Average Change:** Estimates future membership using the average monthly change between the first and most recent observations in the dataset.

Both methods assume that historical membership trends are informative of future membership under existing operational conditions.

### Scenario Forecast

The scenario forecast builds upon the selected status quo forecast by estimating changes in the number of new BLS AICs generated through the recruitment pipeline.

The recruitment funnel consists of four stages:

1. Applications
2. Approved applicants
3. Academy graduates
4. New BLS AICs

Baseline conversion rates are derived from VB Rescue's 2025 recruitment data. Users can adjust these rates relative to their baseline values and modify assumptions regarding application volume, academy capacity, seat utilization, and pipeline delay.

The estimated difference in annual new BLS AICs between the baseline and the selected scenario is incorporated into the status quo membership forecast after accounting for the specified pipeline delay.

Additional information regarding these calculations is available in the Scenario Details tab.

## Assumptions and Limitations

- Historical membership trends may not fully reflect future operational conditions.
- Recruitment funnel conversion rates are based on 2025 data and may change over time.
- Scenario projections assume that changes in recruitment outcomes translate into corresponding changes in active BLS membership, with other factors remaining constant.
- The model does not independently forecast volunteer departures or changes in retention.
- Forecast uncertainty generally increases over longer forecasting horizons.

The dashboard is intended to serve as an operational planning tool rather than an exact prediction of future membership.

## Maintenance

The application was developed in R using the Shiny framework. Future modifications can be made directly to the application R script.

As additional data become available, VB Rescue should periodically review the baseline recruitment funnel conversion rates, academy capacity assumptions, and pipeline delay to ensure that the dashboard continues to reflect current operations.

Changes to the application source code or default dataset must be redeployed to take effect in the hosted version.

## Project Team

Biokind Analytics @ University of Virginia  
Fall 2026

- Jess Zhou — Project Lead
- Alexa Stein — Project Analyst
- Janie Brockenbrough — Project Analyst
- Tyler Long — Project Analyst
- Wenwan Xu — Project Analyst

## Acknowledgments

This project was completed by Biokind Analytics at the University of Virginia in partnership with the Virginia Beach Rescue Foundation during the Fall 2026 semester.

We thank the Virginia Beach Rescue Foundation for providing the data, operational context, and feedback that supported the development of this dashboard.

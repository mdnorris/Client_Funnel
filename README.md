# Client Funnel Analysis

An R script that measures how clients move from a first inquiry to a first visit, and how long each step takes.

## What it measures

For inquiries created from January to April 2019, by month:

- **Conversion:** the share of inquiries that reached each stage
- **Counts:** the number of inquiries at each stage
- **Timing:** the average days from inquiry to each stage

The stages are notified, accepted, scheduled and first visit.

## How it works

1. Load an export of inquiries and claims, and convert the date columns.
2. Calculate the days from the inquiry to each later stage.
3. Remove rows with negative intervals, which are date entry errors.
4. Remove inquiries whose visit came more than 21 days later. Inquiries with no visit are kept.
5. Calculate the metrics for each month and write them to `output.csv`.

The cleaned rows are also saved to `test.csv`.

## Running it

The input data is not included. The script reads a file named `df.csv` with these columns:

| Column | Contents |
| --- | --- |
| `claim_patient_id` | Patient ID on the claim |
| `claim_service_date` | Visit date |
| `inquiry_created_time` | Inquiry date |
| `client_ref_notified_at` | Notification date |
| `inquiry_accepted_time` | Acceptance date |
| `inquiry_scheduled_time` | Scheduling date |

Dates use the `YYYY-MM-DD` format. Before running `client_funnel.R`, change the paths in `setwd()` and `read.csv()`.

**Stack:** R, with lubridate, dplyr, data.table and naniar

Let's forget the code for a moment. Imagine you're explaining this project to a new employee who joined the company yesterday.

I'll explain the business problem first, then the files, then how the two models work together.

# **1. What is this project trying to do?**

Imagine a jewellery company has 3,000 stores.

Those stores fall into two categories:

- **Category A – Stores with traffic counters:** These stores have physical devices that count how many customers enter the store.
- **Category B – Stores without traffic counters:** These stores don't have those devices. But the company still has their sales and transaction information.

The company wants to know the daily customer traffic for all its stores.

The problem is that some stores have no traffic data, and even stores with counters sometimes have missing daily readings.

That's why the company built two models.

# **2. First, where does the information come from?**

Think of these files as different departments providing information to our project.

**The important input files**

**1.&#x20;**`full_traffic_history_storehours.csv`

Contains historical traffic-counter readings: store, date, traffic in, traffic out and related data.

This tells us which stores have recorded traffic readings.

**2.&#x20;**`location_tbl.csv`

Contains the company's store master list and store information, such as store number, banner, channel and opening/closing dates.

This tells us which stores exist, including stores that have no traffic history.

**3.&#x20;**`full_sales_and_transactions_merch_positive.csv`

Contains store-level sales and transaction information.

This provides useful information even when a store has no traffic counter.

**4.&#x20;**`time_dimension_tbl.csv`

Contains calendar information, including fiscal year, month, week and day.

This helps create daily records for stores.

These are the input files read by the scripts. The uploaded code shows their file paths, but does not document the upstream process that originally generates each source file.&#x20;

output(10).txt



# **3. Now imagine the project receives these 5 stores**

Let's use a small example.

| Store   | Has traffic counter? | Has sales data? |
| ------- | -------------------- | --------------- |
| Store A | Yes                  | Yes             |
| Store B | Yes                  | Yes             |
| Store C | Yes                  | Yes             |
| Store D | No                   | Yes             |
| Store E | No                   | Yes             |

The project needs to produce daily traffic for all five stores.

But there is a problem:

- Store A has traffic readings for every day.
- Store B has a counter, but some days have missing readings.
- Store C has a counter, but some days have missing readings.
- Store D has no counter.
- Store E has no counter.

How do we handle this?

# **4. Script 3: Model 1 handles stores with counters**

First, Script 3 reads the traffic history file.

It identifies stores that have at least one positive historical `traffic_out` reading.

For example:

| Store | Historical traffic readings | Script 3 classification         |
| ----- | --------------------------- | ------------------------------- |
| A     | 100, 150, 200               | Counter store                   |
| B     | 120, 0, 180                 | Counter store                   |
| C     | 100, 0, 150                 | Counter store                   |
| D     | No positive readings        | Not identified as counter store |
| E     | No positive readings        | Not identified as counter store |

Now Script 3 focuses on A, B and C.

It creates a daily calendar for these stores and compares their traffic readings with their transaction information.

For example:

| Store | Date   | Transactions | Actual traffic |
| ----- | ------ | ------------ | -------------- |
| A     | Monday | 100          | 120            |
| B     | Monday | 80           | Missing        |
| C     | Monday | 90           | Missing        |

The system identifies records that need traffic estimation using its missing-day rule.

Then Model 1 predicts the missing traffic.

**Script 3 output**

Illustrative example

| Store | Traffic | Status   |
| ----- | ------- | -------- |
| A     | 120     | complete |
| B     | 95      | missing  |
| C     | 110     | missing  |

- `complete` = actual/complete counter-store record.
- `missing` = traffic predicted by Model 1.
- `complete_zero` = zero-transaction record retained separately.

  Output CSV

  `traff_tbl_all_w_missing_merch_3.21_w_FY25.csv`

This is the important part: Script 3 does not process stores D and E as non-counter stores. It focuses on the counter-store population.

# **5. Script 4: Model 2 handles stores without counters**

Now comes the part you were struggling with.

Script 4 needs to handle D and E.

But how does it know D and E exist if they don't have traffic history?

Remember the `location_tbl.csv` file?

That file contains the company's store master list.

Script 4 takes that complete list and removes stores already identified as counter stores.

What remains is the list of eligible non-counter stores.

For our example:

**Company store master list**

From `location_tbl.csv`

Store A

Store B

Store C

Store D

Store E

**Remove counter stores**

Store A

Store B

Store C

**Remaining eligible non-counter stores**

Store D

Store E

This is the role of `anti_join()` in creating `no_traff_locs_tbl`.

Now Script 4 creates daily records for D and E using:

- Store information from `location_tbl.csv`.
- Dates from `time_dimension_tbl.csv`.
- Sales and transactions from the sales/transactions file.
- Other features required by Model 2.

It then uses the trained Model 2 to estimate traffic for eligible non-counter stores with transactions.

For example:

| Store | Transactions | Model 2 traffic |
| ----- | ------------ | --------------- |
| D     | 75           | 90              |
| E     | 110          | 130             |

These are estimated traffic values, not actual counter readings.

# **6. Finally, Script 4 combines everything**

This is the most important part of the entire story.

Script 4 takes two groups of data:

Input 1 — From Script 3

**Counter stores**

- Actual traffic readings.
- Model 1 predicted missing traffic.
- Zero-transaction records.

Input 2 — Created inside Script 4

**Non-counter stores**

- Store information from the location master.
- Sales and transaction data.
- Model 2 predicted traffic.
- Zero-transaction records.

**Final combined traffic dataset**

Traffic records for both counter and non-counter stores.

**Final output files**

- `traff_tbl_complete_missing_imputed_merch_pos_3_21_w_FY25.csv`
- `cds_traffic.csv`
- Timestamped update logs and sandbox update CSV.

Script 4 also adds two important classifications:

| Column                | Meaning                                                     |
| --------------------- | ----------------------------------------------------------- |
| `complete_day_status` | Describes the record's traffic status/provenance            |
| `store_group`         | Describes whether the store is a counter or projected store |

For `store_group`:

- `traffic_store` = identified counter store.
- `projected_store` = store not found in the counter-store list.

One detail: Script 4 labels all non-counter daily records `imputed` before scoring. Zero-transaction records are excluded from Model 2 scoring but later added back. So `imputed` does not guarantee that Model 2 actually predicted every individual record.

output(10).txt

# **7. The entire project in one picture**

**Input files**

Traffic history + Store master + Sales/transactions + Calendar

**Identify store populations**

Traffic history identifies counter stores; location master supplies the full store list.

**Script 3**

Counter stores

**Model 1**

Predict missing daily traffic

**Script 4**

Non-counter stores

**Model 2**

Estimate daily traffic

**Combine both populations**

Final traffic dataset for all eligible stores

**CDS traffic output**

Traffic, store group and record status

## **8. If you remember only five things**

1. `full_traffic_history_storehours.csv` tells us which stores have recorded counter traffic.
2. `location_tbl.csv` tells us which stores exist, including those without counter traffic.
3. Script 3 uses Model 1 to fill missing traffic for identified counter stores.
4. Script 4 finds eligible non-counter stores using the location master and uses Model 2 to estimate their traffic.
5. Script 4 combines both populations and produces the final traffic output.










There are two important columns in the pipeline: `complete_day_status` and `store_group`.

### **1. Stage 3 output — Model 1**

File: `traff_tbl_all_w_missing_merch_3.21_w_FY25.csv`

| Column: `complete_day_status` | Meaning                                     |
| ----------------------------- | ------------------------------------------- |
| `complete`                    | Actual/complete counter traffic             |
| `missing`                     | Predicted traffic by Model 1                |
| `complete_zero`               | Zero-transaction record retained separately |

Stage 3 uses `complete_day_status` to distinguish these records.

### **2. Stage 4 output — Model 2 + combined data**

File: `traff_tbl_complete_missing_imputed_merch_pos_3_21_w_FY25.csv`

| Column                | Values            | Meaning                                                                 |
| --------------------- | ----------------- | ----------------------------------------------------------------------- |
| `complete_day_status` | `complete`        | Actual/complete counter traffic                                         |
| `complete_day_status` | `missing`         | Model 1 prediction                                                      |
| `complete_day_status` | `imputed`         | Non-counter record; may be Model 2 predicted or zero-transaction record |
| `store_group`         | `traffic_store`   | Counter store                                                           |
| `store_group`         | `projected_store` | Non-counter store                                                       |

**Important distinction:**

- `complete_day_status` tells you the record's status.
- `store_group` tells you the store category.

### **Quick reference**

| Traffic type                        | `complete_day_status` | `store_group`     |
| ----------------------------------- | --------------------- | ----------------- |
| Actual counter traffic              | `complete`            | `traffic_store`   |
| Model 1 prediction                  | `missing`             | `traffic_store`   |
| Model 2 prediction                  | `imputed`             | `projected_store` |
| Non-counter zero-transaction record | `imputed`             | `projected_store` |

One limitation: `imputed` alone cannot confirm that Model 2 actually generated a prediction. The current script does not create a separate status value for that distinction.&#x20;


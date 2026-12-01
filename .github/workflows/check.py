Imagine you are managing a jewellery company with hundreds of stores. Every day, each store generates a traffic number — how many customers visited that store.

Your boss asks you a simple question:

**"How did our store traffic perform in FY2027 compared with FY2026?"**

The problem is that the two years don't necessarily have the same data. Some days have actual traffic, some have predicted traffic, and some are confirmed zero-traffic days.

Our Python script solves this by acting like a careful accountant. It checks the records, finds equivalent days in both years, and compares them fairly.

Let's follow the story.

## **1. First, the script opens the Stage 3 CSV**

Think of the CSV as a big register containing traffic records for every store and every date.

A record might look like this:

| Store | Banner | FY   | Week | Day | Traffic | Status   |
| ----- | ------ | ---- | ---- | --- | ------- | -------- |
| A1048 | KAY    | 2026 | 20   | 3   | 100     | complete |
| A1048 | KAY    | 2027 | 20   | 3   | 120     | complete |

The script doesn't need every column. It only takes the columns needed to identify a store-day, classify its traffic, and compare the two years.

## **2. Next, it gives every record an identity**

The script checks `complete_day_status` and `traffic_out`.

It puts each record into one of five categories:

| Original status | Traffic | Script classification |
| --------------- | ------- | --------------------- |
| complete        | 100     | ACTUAL                |
| missing         | 120     | PREDICTED             |
| complete_zero   | 0       | CONFIRMED_ZERO        |
| complete_zero   | 50      | REVIEW                |
| Anything else   | Any     | UNKNOWN               |

Why do this?

Because not every traffic number has the same meaning.

- ACTUAL means the traffic was recorded.
- PREDICTED means the traffic was estimated by the model.
- CONFIRMED_ZERO means the store genuinely had zero traffic.
- REVIEW means the status and traffic value contradict each other.
- UNKNOWN means the record doesn't fit the expected rules.

The script doesn't treat REVIEW and UNKNOWN records as valid comparison data.

## **3. Then, it decides how far into FY2027 to compare**

Imagine FY2027 data is available only up to:

- Fiscal week 20
- Day of week 3

That becomes the comparison cutoff.

The script says:

"We have FY2027 data up to Wednesday of week 20. Therefore, I'll compare both years only up to that equivalent point."

This prevents an unfair comparison where FY2026 has a full year of data but FY2027 has only a partial year.

## **4. Now comes the most important part: finding matching days**

Imagine Store A1048 belongs to KAY.

The script looks for the same store, same banner, same fiscal week, and same weekday in both years.

**Store A1048 — KAY**

FY2026

# **100**

Week 20 · Wednesday

FY2027

# **120**

Week 20 · Wednesday

**Matched store-day**

Valid pair

Both records refer to the same store and equivalent fiscal weekday, so they can be compared.

The matching key is:

`ssc_store_number + banner + fiscal_week + day_of_week`

The script repeats this process across all stores and eligible days.

If a matching record doesn't exist in one year, that store-day is excluded from that particular comparison.

## **5. Now the script creates three separate comparisons**

This is the most important design decision.

We don't calculate everything together. We create three independent comparisons.

### **Comparison A: Actual traffic**

The script asks:

"Where do I have ACTUAL traffic in both FY2026 and FY2027 for the same store-day?"

Example:

| FY2026        | FY2027        | Include? |
| ------------- | ------------- | -------- |
| Actual 100    | Actual 120    | Yes      |
| Predicted 100 | Actual 120    | No       |
| Actual 100    | Predicted 120 | No       |

Only actual-versus-actual pairs are included.

### **Comparison B: Predicted traffic**

Now the script asks:

"Where do I have PREDICTED traffic in both years for the same store-day?"

| FY2026        | FY2027        | Include? |
| ------------- | ------------- | -------- |
| Predicted 100 | Predicted 120 | Yes      |
| Actual 100    | Predicted 120 | No       |
| Predicted 100 | Actual 120    | No       |

Only predicted-versus-predicted pairs are included.

### **Comparison C: Final traffic**

This comparison is different.

The script asks:

"How much total traffic did the business have, regardless of whether the number came from actual data, prediction, or a confirmed zero?"

It includes:

- ACTUAL
- PREDICTED
- CONFIRMED_ZERO

Example:

| FY2026           | FY2027        | Include? |
| ---------------- | ------------- | -------- |
| Actual 100       | Actual 120    | Yes      |
| Predicted 100    | Predicted 120 | Yes      |
| Predicted 100    | Actual 120    | Yes      |
| Confirmed zero 0 | Actual 120    | Yes      |
| Review 50        | Actual 120    | No       |

Notice something important: **Final traffic allows an actual record in one year to match a predicted record in the other year.**

That is intentional because final traffic represents the combined business traffic, not just one data source.

## **6. After matching, it calculates the totals**

Suppose the matched records for one banner produce:

| Metric            | FY2026 | FY2027 |
| ----------------- | ------ | ------ |
| Actual traffic    | 10,000 | 11,000 |
| Predicted traffic | 2,000  | 2,400  |
| Final traffic     | 12,000 | 13,400 |

The script calculates:

**Traffic difference**

\\[ FY2027 - FY2026 \\]

**YoY percentage**

\\[ \frac{FY2027-FY2026}{FY2026}\times100 \\]

For final traffic:

\\[ \frac{13,400-12,000}{12,000}\times100 =11.67\\% \\]

So final traffic increased by 11.67%.

The same calculations happen separately for actual and predicted traffic.

## **7. Finally, it creates the summary CSV**

The script groups the results by banner and adds an ALL BRANDS summary.

The output contains the comparison results, such as:

- Banner
- FY2026 traffic
- FY2027 traffic
- Traffic difference
- YoY percentage
- Matched stores
- Matched store-days

It then saves one final CSV.

## **The entire logic in one picture**

**Stage 3 CSV**

All store traffic records

**Classify traffic records**

Actual · Predicted · Confirmed Zero · Review · Unknown

**Determine FY2027 cutoff**

Use equivalent period in both years

**Match equivalent store-days**

Same store · Banner · Fiscal week · Weekday

**Actual**

Actual vs Actual

**Predicted**

Predicted vs Predicted

**Final**

Actual + Predicted + Zero

**Calculate YoY and export CSV**

## **One important thing you should understand**

This method gives you an **apple-to-apple comparison of matched store-days**. But it does not automatically guarantee that the results represent every store in the business.

For example, if 100 stores exist but only 70 have matching records in both years, the calculation represents those 70 matched stores.

Also, matching `fiscal_week + day_of_week` assumes the fiscal calendars align between FY2026 and FY2027. If they don't, the matching logic needs adjustment.

**Test your understanding:**

Suppose a store has:

- FY2026: Predicted traffic = 80
- FY2027: Actual traffic = 100
- Both records have the same store, banner, fiscal week, and weekday.

Which comparisons include this pair?

1. Actual
2. Predicted
3. Final

The correct answer is **Final only**.

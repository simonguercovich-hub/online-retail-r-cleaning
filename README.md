# Online Retail II — Data Cleaning & Exploratory Analysis (R)

Reproducible data auditing, cleaning, and exploratory analysis workflow in R (`tidyverse`, `readxl`, `scales`) using the **Online Retail II** dataset (Dec 2009 – Dec 2011).

## Data Audit & Cleaning
- Raw rows across both sheets (`Year 2009-2010` and `Year 2010-2011`): **1,067,371**
- Excluded: **19,494** cancellation invoices (`Invoice` starting with `"C"`), **22,950** rows with `Quantity <= 0`, and **6,207** rows with `Price <= 0`
- Clean transaction rows retained: **1,041,670 (97.6%)**, totaling **£20.97M** across **40,077** unique invoices

## Key Findings
- **Customer ID coverage:** **805,549** rows (**84.6%** of revenue, **£17.74M**) include a `Customer ID`; **15.4%** (**£3.23M**) lack it and would be dropped in customer-level filtering.
- **Monthly seasonality:** Revenue and order volume peak in **November** (**£1.47M** in Nov 2010; **£1.51M** in Nov 2011), while **December** shows fewer orders with a higher average ticket (**£810** in Dec 2010; **£780** in Dec 2011). Dec 2011 is partial.
- **Geography:** The **United Kingdom** accounts for **£17.87M** of net revenue, followed by EIRE, Netherlands, Germany, and France.

## Visuals
- `Output/facturacion_mensual.png`
- `Output/cobertura_customer_id.png`
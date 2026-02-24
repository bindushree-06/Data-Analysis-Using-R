# ShopCompare — Real Dataset Version
## R Shiny Product Comparison Dashboard

---

## STEP 1 — Download These 3 Datasets from Kaggle

### 1. Amazon Sales Dataset
- URL: https://www.kaggle.com/datasets/karkavelrajaj/amazon-sales-dataset
- File to download: `amazon.csv`
- Columns the app uses:

| Column in CSV         | What it means           |
|-----------------------|-------------------------|
| product_name          | Product title           |
| actual_price          | MRP / original price    |
| discounted_price      | Selling price           |
| discount_percentage   | Discount %              |
| rating                | Star rating (out of 5)  |
| rating_count          | Number of reviews       |
| category              | Product category        |
| about_product         | Product description     |

---

### 2. Flipkart Products Dataset (PromptCloud)
- URL: https://www.kaggle.com/datasets/PromptCloudHQ/flipkart-products
- File to download: `flipkart_com-ecommerce_sample.csv`
- Columns the app uses:

| Column in CSV           | What it means          |
|-------------------------|------------------------|
| product_name            | Product title          |
| retail_price            | MRP / original price   |
| discounted_price        | Selling price          |
| overall_rating          | Star rating (out of 5) |
| product_rating          | Fallback rating        |
| product_category_tree   | Category               |
| description             | Product description    |

---

### 3. Myntra Products Dataset
- URL: https://www.kaggle.com/datasets/ronakbokaria/myntra-products-dataset
- File to download: `myntra.csv`
- Columns the app uses:

| Column in CSV   | What it means         |
|-----------------|-----------------------|
| product_name    | Product title         |
| mrp             | MRP / original price  |
| price           | Selling price         |
| rating          | Star rating           |
| rating_count    | Number of ratings     |
| category        | Product category      |
| brand           | Brand name            |

> Note: The app auto-detects Myntra column names even if they differ slightly.

---

## STEP 2 — Install R Packages

```r
install.packages(c(
  "shiny",
  "shinydashboard",
  "ggplot2",
  "plotly",
  "dplyr",
  "tidyr",
  "DT",
  "stringr",
  "scales"
))
```

---

## STEP 3 — Run the App

```r
shiny::runApp("app.R")
```

Or open `app.R` in RStudio → click **Run App**

---

## How to Use

1. Upload Amazon CSV using the "Amazon CSV" button
2. Upload Flipkart CSV using the "Flipkart CSV" button
3. Upload Myntra CSV using the "Myntra CSV" button
4. Type a product name (e.g. "shirt", "laptop", "phone", "watch")
5. Click **Compare Now**

---

## What You Get

| Tab               | What it shows                                      |
|-------------------|----------------------------------------------------|
| Price Comparison  | Avg price, MRP bar, min/max range per platform     |
| Ratings & Reviews | Star rating vs review volume comparison            |
| Discount Analysis | Avg discount % and effective savings comparison    |
| Radar Overview    | Spider chart — all dimensions at once              |
| Best Buy          | Weighted score ranking + recommendation            |
| Data Table        | Full numbers, sortable, with score bar             |

---

## Scoring Formula (Best Buy)

| Factor           | Weight |
|-----------------|--------|
| Price (lower)   | 30%    |
| Rating          | 30%    |
| Discount        | 15%    |
| Match Count     | 15%    |
| Review Volume   | 10%    |

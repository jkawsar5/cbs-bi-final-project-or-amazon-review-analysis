# Section I: Data Loading and Pre-Processing
# Question 1: Import and Merge Datasets

library(readxl)
library(readr)
library(dplyr)

# Read Excel dataset (has headers in first row)
df1 <- read_excel("~/Desktop/CBS/BI/Final Exam/amazon_reviews_01.xlsx", col_names = TRUE)

# Read CSV dataset (no headers in raw file)
df2 <- read_csv("~/Desktop/CBS/BI/Final Exam/amazon_reviews_02.csv", col_names = FALSE)
colnames(df2) <- c("asin", "name", "date", "rating", "review")

# Merge the two datasets (row bind)
df <- bind_rows(df1, df2)

# Export combined data to CSV
write.csv(df, "amazon_reviews.csv", row.names = FALSE)

# Question 2: Display Data Structure

str(df)
## tibble [2,782 × 5] (S3: tbl_df/tbl/data.frame)
## $ asin  : chr [1:2782] "B01GE1K5BW" "B01GCESDT2" "B07CNVJ241" "B074M1ZPHP" ...
## $ name  : chr [1:2782] "Titan-Analog-Black-Dial-Watch-NK1730SL02" "Society-Tea-Regular-250g-Pouch" "Titan-Karishma-Analog-Black-Watch-NK1639SM02" "Himalaya-Herbals-Baby-Lotion-400ml" ...
## $ date  : POSIXct[1:2782], format: "2018-01-25" "2016-01-13" "2019-06-08" "2019-06-13" ...
## $ rating: num [1:2782] 4 5 1 5 5 5 4 3 5 5 ...
## $ review: chr [1:2782] "The watch looks magnificent. But the box in which the watch was packed by the seller is very dusty." "Tasted Society Tea Regular Tea first time at my friends's home in Mumbai and found it very good. could not find"| __truncated__ "Guys... pls dont buy this.. this is not original titan watches.. this is first copy watches.. the pacKaging is really bad.." "Another amazing product from Himalaya nonsticky with lovely fragrance ... I m using it from long n  happy with it" ...
dim(df)
## [1] 2782    5


# Question 3: Convert Dates and Filter by Range

library(lubridate)
library(dplyr)
# Convert 'date' to Date class and sort by date (newest first)
# convert to Date type (drop time)
df$date <- as.Date(df$date)
# sort by date, descending
df_en <- df %>% arrange(desc(date))
# Filter for dates from 2016-01-01 (inclusive) to 2020-09-30 (inclusive)
df <- df %>% filter(date >= as.Date("2016-01-01") & date <= as.Date("2020-09-30"))

# Check the new date range
summary(df$date)
## Min.      1st Qu.       Median         Mean      3rd Qu.         Max. 
## "2016-01-13" "2018-10-20" "2019-07-11" "2019-06-11" "2020-05-28" "2020-09-30"

# Question 4: Extract Year, Month, Day

# Extract and convert all to numeric
df$year  <- as.numeric(year(df$date))
df$month <- as.numeric(month(df$date))
df$day   <- as.numeric(day(df$date))

# Confirm all are numeric
str(df[, c("year", "month", "day")])
## tibble [2,740 × 3] (S3: tbl_df/tbl/data.frame)
## $ year : num [1:2740] 2020 2020 2020 2020 2020 2020 2020 2020 2020 2020 ...
## $ month: num [1:2740] 9 9 9 9 9 9 9 9 9 9 ...
## $ day  : num [1:2740] 30 30 30 30 29 29 28 28 27 27 ...

# Question 5: Check and Remove Duplicates

# Count duplicate rows in df
dup_count <- sum(duplicated(df))
dup_count
## [1] 1370

# Remove duplicate rows
df <- distinct(df)

# Verify removal
sum(duplicated(df))
## [1] 0

nrow(df)
## [1] 1370

# Section II: Exploratory Data Analysis
# Question 1:Ratings by Year (Grouped Bar Chart)
library(ggplot2)

# Count reviews by year and rating
year_rating_counts <- df %>%
group_by(year, rating) %>%
summarize(count = n(), .groups="drop")

# Plot grouped bar chart
ggplot(year_rating_counts, aes(x=factor(year), y=count, fill=factor(rating))) +
geom_bar(stat="identity", position="dodge") +
xlab("Year") + ylab("Ratings") +
labs(fill="Rating") +
ggtitle("Distribution of Ratings by Year") +
theme_minimal()

# Question 2: Monthly Reviews and Average Rating

monthly_summary <- df %>%
  group_by(month) %>%
  summarize(
    `Number of reviews` = n(),
    `Average rating` = round(mean(rating), 2),
    .groups = "drop"
  )
monthly_summary
## # A tibble: 12 × 3
## month `Number of reviews` `Average rating`
## <dbl>               <int>            <dbl>
## 1     1                  89             3.99
## 2     2                  70             3.4 
## 3     3                  98             3.76
## 4     4                  61             3.79
## 5     5                  98             3.61
## 6     6                 145             3.97
## 7     7                 181             3.82
## 8     8                 202             3.69
## 9     9                 146             3.52
## 10    10                 121             4.06
## 11    11                  91             3.55
## 12    12                  68             3.94

# Question 3: Most-Reviewed Product and Ratings Over Time

# Let’s see which product is reviewed the most
top_product <- df %>%
  count(asin, name, sort = TRUE) %>%
  slice(1)
top_product
## # A tibble: 1 × 3
## asin       name                                   n
## <chr>      <chr>                              <int>
##  1 B002ZVK88G MYSORE-SANDAL-Mysore-Sandal-Talcum    10

# Data for the top product
df_top <- filter(df, asin == "B002ZVK88G") %>% arrange(date)

# Plot ratings over time for this product
ggplot(df_top, aes(x = date, y = rating)) +
  geom_line(color="blue") +
  geom_point(color="blue") +
  xlab("Date") + ylab("Rating") +
  ggtitle(paste("Review Ratings Over Time for:", top_product$name))+
  theme_minimal()

# Section III: Text Mining
# Question 1:Language Detection (CLD3)

library(cld3)
# Detect language for each review text
df$lang <- detect_language(df$review)

# Count reviews by detected language
lang_counts <- df %>% count(lang, sort = TRUE)
print(lang_counts)
# A tibble: 29 × 2
## lang        n
## <chr>   <int>
## 1 en       1187
## 2 NA        111
## 3 lt          9
## 4 no          7
## 5 af          4
## 6 haw         4
## 7 lb          4
## 8 ru-Latn     4
## 9 tg          4
## 10 zu          4
## # ℹ 19 more rows
## # ℹ Use `print(n = ...)` to see more rows

# Replace NA with "undetected" for better visualization
df$lang[is.na(df$lang)] <- "undetected"

# Re-count after replacing NA
lang_counts <- df %>% count(lang, sort = TRUE)

# Plot language distribution
ggplot(lang_counts, aes(x = reorder(lang, -n), y = n)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  labs(title = "Language Distribution of Reviews",
       x = "Language", y = "Number of Reviews") +
  theme_minimal()

# Subset reviews written in the most frequent language (English)
df<- df %>% filter(lang == "en")

# Question 2:Word Cloud of Frequent Words
library(tidytext)
library(wordcloud)
library(RColorBrewer)
library(dplyr)
library(stringr)

# load a list of English stop words
data("stop_words")

# Tokenize reviews into words and remove stop words
word_freq <- df_en %>%
  unnest_tokens(word, review) %>%
  anti_join(stop_words, by = "word") %>%  # drop common stopwords
  filter(str_detect(word, "[a-z]")) %>%  # keep only actual words (letters)
  count(word, sort = TRUE)

# Examine top 10 words
head(word_freq, 10)
## # A tibble: 10 × 2
## word        n
## <chr>   <int>
##  1 product   687
## 2 skin      295
## 3 tea       291
## 4 amazon    199
## 5 hair      190
## 6 soap      184
## 7 time      167
## 8 buy       160
## 9 quality   151
## 10 watch     145

# Create a word cloud of the 100 most frequent words
set.seed(123)
wordcloud(words = word_freq$word, freq = word_freq$n, 
          max.words = 100, colors = brewer.pal(8, "Dark2"))

# Question 3:Sentiment Analysis (AFINN) & Trend for a Specific Product

library(tidytext)
library(tidyr)
library(dplyr)

# Create English-only version from already-filtered df
df_en <- df  # df was already filtered to lang == "en"

# give each review a unique ID
df_en <- df_en %>%
  mutate(review_id = row_number())

# Now calculate sentiment score for each review
df_sentiment <- df_en %>%
  unnest_tokens(word, review) %>%
  inner_join(get_sentiments("afinn"), by = "word") %>%
  group_by(review_id) %>%
  summarize(sentiment_score = sum(value), .groups = "drop")

# Join sentiment score back to main English df
df_en <- right_join(df_sentiment, df_en, by = "review_id") %>%
  tidyr::replace_na(list(sentiment_score = 0))

target_asin <- "B003OPTXW4"
df_target <- df_en %>% filter(asin == target_asin) %>% arrange(date)

ggplot(df_target, aes(x = date, y = sentiment_score)) +
  geom_bar(stat="identity", fill="steelblue") +
  xlab("Date") + ylab("Sentiment Score") +
  ggtitle(paste("Sentiment Score Over Time for", target_asin))

# Question 4: Categorize Reviews by Product Type (Soap, Tea, Watch)

# Filter reviews for products whose name contains "Soap" or "Tea" or "Watch"
df_type <- df %>%
  filter(str_detect(name, regex("Soap|Tea|Watch", ignore_case = TRUE))) %>%
  mutate(type = case_when(
    str_detect(name, regex("Soap", ignore_case = TRUE))  ~ "Soap",
    str_detect(name, regex("Tea", ignore_case = TRUE))   ~ "Tea",
    str_detect(name, regex("Watch", ignore_case = TRUE)) ~ "Watch"
  ))

# Count how many reviews fall into each category
table(df_type$type)
## Soap   Tea Watch 
## 141   144   138 

# Section IV:Predictive Modeling
# Question 1: This is a descriptive question and does not require any code.

# Question 2: Random Forest Model Implementation and Results
library(randomForest)
library(caret)

# Prepare modeling dataset
model_df <- df_en %>%
  mutate(
    type = case_when(
      str_detect(name, regex("Soap", ignore_case=TRUE))  ~ "Soap",
      str_detect(name, regex("Tea", ignore_case=TRUE))   ~ "Tea",
      str_detect(name, regex("Watch", ignore_case=TRUE)) ~ "Watch",
      TRUE ~ "Other"
    ),
    rating = factor(rating, levels = 1:5)  # target as factor
  ) %>%
  select(year, month, day, sentiment_score, type, rating)

# Split data into training and testing sets (80/20 split)
set.seed(28)  # setting my random seed for reproducibility
train_index <- createDataPartition(model_df$rating, p = 0.8, list = FALSE)
train_data <- model_df[train_index, ]
test_data  <- model_df[-train_index, ]

# Train a Random Forest classifier with 500 trees
rf_model <- randomForest(rating ~ year + month + day + sentiment_score + type,
                         data = train_data, ntree = 500, importance = TRUE)
rf_model

## Call:
##  randomForest(formula = rating ~ year + month + day + sentiment_score +      type, data = train_data, ntree = 500, importance = TRUE) 
## Type of random forest: classification
## Number of trees: 500
## No. of variables tried at each split: 2

## OOB estimate of  error rate: 30.36%
## Confusion matrix:
##  1 2  3  4   5 class.error
## 1 154 2  2  9  37   0.2450980
## 2  17 8  0  0  22   0.8297872
## 3  13 0 24  1  33   0.6619718
## 4  15 2  2 62  68   0.5838926
## 5  35 3  7 21 415   0.1372141

# Evaluate on test set
predictions <- predict(rf_model, newdata = test_data)
confusionMatrix(predictions, test_data$rating)$overall['Accuracy']
## Accuracy 
## 0.6170213
# Accuracy isn't great, but seems acceptable for now.

importance(rf_model)
## 1         2        3        4         5 MeanDecreaseAccuracy MeanDecreaseGini
## year             15.69805 14.240155 24.64988 30.68608 15.776578             37.66685          56.9460
## month            23.76287 15.208156 28.93577 37.82295 15.521153             45.87925         108.0010
## day              19.76915 18.012069 32.48163 38.51307 19.316282             46.85523         153.1092
## sentiment_score 108.08425 19.181676 35.19435 45.78242 63.289948            121.47447         204.0095
## type             20.63844  9.034077 25.38713 22.43437  9.817499             32.31073          43.9190

varImpPlot(rf_model)
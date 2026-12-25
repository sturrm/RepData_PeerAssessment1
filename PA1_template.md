---
title: "Reproducible Research: Peer Assessment 1"
output: 
  html_document:
    keep_md: true
---


```r
knitr::opts_chunk$set(echo = TRUE, fig.path = "figure/", warning = FALSE, message = FALSE)
library(ggplot2)
```

## Loading and preprocessing the data

Unzip `activity.zip` if `activity.csv` is not already in the working directory, load the dataset, and convert the `date` column to `Date` format.


```r
if (!file.exists("activity.csv") && file.exists("activity.zip")) {
  unzip("activity.zip")
}

activity <- read.csv("activity.csv", stringsAsFactors = FALSE)
activity$date <- as.Date(activity$date, format = "%Y-%m-%d")

str(activity)
```

```
## 'data.frame':	17568 obs. of  3 variables:
##  $ steps   : int  NA NA NA NA NA NA NA NA NA NA ...
##  $ date    : Date, format: "2012-10-01" "2012-10-01" ...
##  $ interval: int  0 5 10 15 20 25 30 35 40 45 ...
```

---

## What is mean total number of steps taken per day?

Ignoring missing values (`NA`), calculate the total number of steps taken per day, plot a histogram, and compute the mean and median.


```r
daily_steps <- aggregate(steps ~ date, data = activity, FUN = sum, na.rm = TRUE)

ggplot(daily_steps, aes(x = steps)) +
  geom_histogram(binwidth = 1000, fill = "#2C7BB6", color = "white") +
  labs(
    title = "Histogram of Total Steps Taken Each Day",
    x = "Total Steps per Day",
    y = "Frequency (Days)"
  ) +
  theme_minimal()
```

![](figure/steps-per-day-1.png)<!-- -->

```r
mean_steps <- mean(daily_steps$steps)
median_steps <- median(daily_steps$steps)

cat("Mean total steps per day:  ", round(mean_steps, 2), "\n")
```

```
## Mean total steps per day:   10766.19
```

```r
cat("Median total steps per day:", round(median_steps, 2), "\n")
```

```
## Median total steps per day: 10765
```

* **Mean:** 10766.19 steps
* **Median:** 10765.00 steps

---

## What is the average daily activity pattern?

Compute the average number of steps taken per 5-minute interval across all days and identify the interval with the highest average.


```r
interval_avg <- aggregate(steps ~ interval, data = activity, FUN = mean, na.rm = TRUE)

ggplot(interval_avg, aes(x = interval, y = steps)) +
  geom_line(color = "#D7191C", linewidth = 0.8) +
  labs(
    title = "Average Daily Activity Pattern",
    x = "5-Minute Interval",
    y = "Average Number of Steps"
  ) +
  theme_minimal()
```

![](figure/daily-pattern-1.png)<!-- -->

```r
max_row <- interval_avg[which.max(interval_avg$steps), ]
cat("5-minute interval with maximum average steps:", max_row$interval,
    "(average:", round(max_row$steps, 2), "steps)\n")
```

```
## 5-minute interval with maximum average steps: 835 (average: 206.17 steps)
```

On average across all days, interval **835** contains the maximum number of steps (206.17 steps).

---

## Imputing missing values

1. Calculate the total number of rows with missing values (`NA`).
2. **Imputation strategy:** Replace each missing `steps` value with the **mean number of steps for that specific 5-minute interval** across all days.
3. Build a new dataset with the imputed values, plot a new histogram, and compare the mean and median against the original estimates.


```r
total_na <- sum(is.na(activity$steps))
cat("Total number of missing values (NAs):", total_na, "\n")
```

```
## Total number of missing values (NAs): 2304
```

```r
# Map interval means to missing values
interval_means <- setNames(interval_avg$steps, interval_avg$interval)
activity_imputed <- activity
na_idx <- is.na(activity_imputed$steps)
activity_imputed$steps[na_idx] <- interval_means[as.character(activity_imputed$interval[na_idx])]

# Verify no NAs remain
cat("Remaining NAs after imputation:", sum(is.na(activity_imputed$steps)), "\n")
```

```
## Remaining NAs after imputation: 0
```

```r
# Daily totals after imputation
daily_steps_imputed <- aggregate(steps ~ date, data = activity_imputed, FUN = sum)

ggplot(daily_steps_imputed, aes(x = steps)) +
  geom_histogram(binwidth = 1000, fill = "#1A9641", color = "white") +
  labs(
    title = "Histogram of Total Steps Taken Each Day (Imputed Data)",
    x = "Total Steps per Day",
    y = "Frequency (Days)"
  ) +
  theme_minimal()
```

![](figure/impute-missing-1.png)<!-- -->

```r
mean_imputed <- mean(daily_steps_imputed$steps)
median_imputed <- median(daily_steps_imputed$steps)

cat("Imputed mean total steps per day:  ", round(mean_imputed, 2), "\n")
```

```
## Imputed mean total steps per day:   10766.19
```

```r
cat("Imputed median total steps per day:", round(median_imputed, 2), "\n")
```

```
## Imputed median total steps per day: 10766.19
```

**Impact of imputing missing data:**
* The **mean** remains unchanged (10766.19 steps) because missing days were filled using interval means.
* The **median** shifts slightly upward from 10765.00 to 10766.19 (matching the mean), and the frequency of days near the center of the distribution increases because previously excluded full-NA days are now included.

---

## Are there differences in activity patterns between weekdays and weekends?

Create a two-level factor (`"weekday"` and `"weekend"`) using the imputed dataset and compare the average 5-minute interval activity in a panel plot.


```r
day_names <- weekdays(activity_imputed$date)
activity_imputed$day_type <- factor(
  ifelse(day_names %in% c("Saturday", "Sunday"), "weekend", "weekday"),
  levels = c("weekday", "weekend")
)

panel_avg <- aggregate(steps ~ interval + day_type, data = activity_imputed, FUN = mean)

ggplot(panel_avg, aes(x = interval, y = steps, color = day_type)) +
  geom_line(linewidth = 0.8, show.legend = FALSE) +
  facet_wrap(~ day_type, ncol = 1) +
  scale_color_manual(values = c("weekday" = "#2C7BB6", "weekend" = "#E66101")) +
  labs(
    title = "Average Steps per 5-Minute Interval: Weekdays vs. Weekends",
    x = "5-Minute Interval",
    y = "Average Number of Steps"
  ) +
  theme_minimal()
```

![](figure/weekday-weekend-1.png)<!-- -->

Activity on **weekdays** starts earlier with a sharper morning peak (around interval 835), whereas **weekend** activity starts later and stays more evenly distributed throughout the afternoon.

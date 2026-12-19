---
title: "Reproducible Research: Personal Activity Monitoring"
output:
  html_document:
    keep_md: true
---

## Loading and preprocessing the data

The dataset contains 5-minute observations of an anonymous individual's step
counts during October and November 2012. We use the `activity.zip` archive
included in the assignment repository and convert dates to R's Date class.


``` r
knitr::opts_chunk$set(echo = TRUE, fig.path = "figure/",
                      fig.width = 8, fig.height = 5, dpi = 120)
if (!file.exists("activity.csv")) {
  unzip("activity.zip", files = "activity.csv")
}
activity <- read.csv("activity.csv", na.strings = "NA")
activity$date <- as.Date(activity$date)
activity$interval <- as.integer(activity$interval)
stopifnot(nrow(activity) == 17568L,
          !anyNA(activity$date), !anyNA(activity$interval))
head(activity)
```

```
##   steps       date interval
## 1    NA 2012-10-01        0
## 2    NA 2012-10-01        5
## 3    NA 2012-10-01       10
## 4    NA 2012-10-01       15
## 5    NA 2012-10-01       20
## 6    NA 2012-10-01       25
```

``` r
dim(activity)
```

```
## [1] 17568     3
```

## Mean total number of steps taken per day

For the initial analysis, rows with missing step counts are excluded. Days with
no observed step counts therefore do not enter the calculation. The remaining
observed step counts are summed for each day.


``` r
daily <- aggregate(steps ~ date, data = activity, FUN = sum)
mean_daily <- mean(daily$steps)
median_daily <- median(daily$steps)
mean_daily
```

```
## [1] 10766.19
```

``` r
median_daily
```

```
## [1] 10765
```


``` r
bins <- seq(0, ceiling(max(daily$steps) / 2500) * 2500, by = 2500)
hist(daily$steps, breaks = bins,
     main = "Daily total steps (observed data)",
     xlab = "Total steps per day", ylab = "Number of days",
     col = "#427EA8", border = "white")
```

![plot of chunk observed-histogram](figure/observed-histogram-1.png)

Across the 53 days with observed data, the mean daily count is
**1.076619 &times; 10<sup>4</sup> steps** and the median is
**1.0765 &times; 10<sup>4</sup> steps**.

## Average daily activity pattern

For each 5-minute interval, we calculate the mean number of steps across all
days with observations. The interval identifiers use HHMM notation, so they are
converted to minutes after midnight for an equally spaced time axis.


``` r
interval_mean <- aggregate(steps ~ interval, data = activity, FUN = mean)
to_minutes <- function(x) (x %/% 100) * 60 + x %% 100
interval_mean$minutes <- to_minutes(interval_mean$interval)
time_ticks <- seq(0, 1440, by = 240)
time_labels <- sprintf("%02d:00", time_ticks %/% 60)
```


``` r
plot(interval_mean$minutes, interval_mean$steps, type = "l",
     lwd = 2, col = "#245B80", xaxt = "n", xlim = c(0, 1440),
     main = "Average daily activity",
     xlab = "5-minute interval (time of day)",
     ylab = "Average steps")
axis(1, at = time_ticks, labels = time_labels)
```

![plot of chunk average-activity](figure/average-activity-1.png)


``` r
peak <- interval_mean[which.max(interval_mean$steps), ]
peak
```

```
##     interval    steps minutes
## 104      835 206.1698     515
```

``` r
peak_time <- sprintf("%02d:%02d", peak$interval %/% 100,
                      peak$interval %% 100)
```

The interval with the highest average activity is **835**
(08:35), with **206.17 steps** on average.

## Imputing missing values


``` r
missing <- is.na(activity$steps)
n_missing <- sum(missing)
n_missing
```

```
## [1] 2304
```

There are **2304 missing observations**. We replace each missing step
count with the mean of the observed step counts for the same 5-minute interval
across other days. This preserves the estimated time-of-day activity pattern
and leaves all observed step counts unchanged. Imputed counts may be fractional
because they represent averages rather than direct measurements.


``` r
activity_imputed <- activity
matching_interval <- match(activity$interval[missing],
                           interval_mean$interval)
activity_imputed$steps[missing] <- interval_mean$steps[matching_interval]

stopifnot(nrow(activity_imputed) == nrow(activity),
          !anyNA(activity_imputed$steps),
          all(activity_imputed$steps[!missing] == activity$steps[!missing]))
sum(is.na(activity_imputed$steps))
```

```
## [1] 0
```


``` r
daily_imputed <- aggregate(steps ~ date, data = activity_imputed, FUN = sum)
mean_imputed <- mean(daily_imputed$steps)
median_imputed <- median(daily_imputed$steps)
comparison <- data.frame(
  dataset = c("Observed", "After imputation"),
  days = c(nrow(daily), nrow(daily_imputed)),
  mean = c(mean_daily, mean_imputed),
  median = c(median_daily, median_imputed)
)
print(comparison, row.names = FALSE)
```

```
##           dataset days     mean   median
##          Observed   53 10766.19 10765.00
##  After imputation   61 10766.19 10766.19
```


``` r
hist(daily_imputed$steps, breaks = bins,
     main = "Daily total steps (after imputation)",
     xlab = "Total steps per day", ylab = "Number of days",
     col = "#338D73", border = "white")
```

![plot of chunk imputed-histogram](figure/imputed-histogram-1.png)

After imputation, the mean is **1.076619 &times; 10<sup>4</sup> steps** and the
median is **1.076619 &times; 10<sup>4</sup> steps**. The mean is essentially
unchanged because the missing observations are entire days and the replacement
profile is constructed from the same observed-day means. The median changes
from 1.0765 &times; 10<sup>4</sup> to 1.076619 &times; 10<sup>4</sup> (a difference
of 1.19 steps). The central histogram bin
increases because the imputed days have the same estimated total. Imputation
does not recover actual missing measurements and may understate variability.

## Weekday versus weekend activity patterns

Using the completed dataset, dates are classified as weekday (Monday to Friday)
or weekend (Saturday or Sunday). R's numeric day of week avoids dependence on
the computer's language settings.


``` r
day_number <- as.POSIXlt(activity_imputed$date)$wday
activity_imputed$day_type <- factor(
  ifelse(day_number %in% c(0, 6), "weekend", "weekday"),
  levels = c("weekday", "weekend")
)
table(activity_imputed$day_type)
```

```
## 
## weekday weekend 
##   12960    4608
```

``` r
by_day_type <- aggregate(steps ~ interval + day_type,
                         data = activity_imputed, FUN = mean)
by_day_type$minutes <- to_minutes(by_day_type$interval)
```


``` r
limits <- c(0, max(by_day_type$steps))
old_par <- par(mfrow = c(2, 1), mar = c(4, 4, 3, 1))
for (group in levels(activity_imputed$day_type)) {
  part <- by_day_type[by_day_type$day_type == group, ]
  plot(part$minutes, part$steps, type = "l", lwd = 2,
       col = if (group == "weekday") "#245B80" else "#338D73",
       main = if (group == "weekday") "Weekdays" else "Weekends",
       xaxt = "n", xlim = c(0, 1440), ylim = limits,
       xlab = "5-minute interval (time of day)", ylab = "Average steps")
  axis(1, at = time_ticks, labels = time_labels)
}
```

![plot of chunk weekday-weekend](figure/weekday-weekend-1.png)

``` r
par(old_par)
```

The weekday pattern has a pronounced morning peak, while activity on weekends
is spread more broadly across the daytime. Using the same vertical and
horizontal scales in both panels makes these differences directly comparable.

## Reproducing the report

From the repository root in an R console with the knitr and markdown packages
installed, run:


``` r
knitr::knit2html("PA1_template.Rmd")
```

This creates the Markdown and HTML reports and the figures used in the report.

---
title: "Reproducible Research: Peer Assessment 1"
output: 
  html_document:
    keep_md: true
---

## Loading and preprocessing the data

The data come from a personal activity monitoring device that recorded the
number of steps taken in five-minute intervals over two months (October and
November 2012). The repository includes `activity.zip`, which contains
`activity.csv`. The code below extracts the CSV only if it is not already
present, reads it with `read.csv()`, converts `date` to a `Date`, and adds a
helper column for plotting.


``` r
library(knitr)
library(lattice)

knitr::opts_chunk$set(
  echo = TRUE,
  warning = FALSE,
  message = FALSE,
  fig.align = "center",
  dpi = 120
)

# Make weekday names predictable when dates are classified later.
invisible(Sys.setlocale("LC_TIME", "C"))
```


``` r
if (!file.exists("activity.csv")) {
  unzip("activity.zip")
}

activity <- read.csv("activity.csv", stringsAsFactors = FALSE)
activity$date <- as.Date(activity$date)

# Convert an HHMM interval (for example, 835 means 08:35) to minutes after midnight.
to_minutes <- function(interval) (interval %/% 100) * 60 + interval %% 100
activity$time_minutes <- to_minutes(activity$interval)

str(activity)
```

```
## 'data.frame':	17568 obs. of  4 variables:
##  $ steps       : int  NA NA NA NA NA NA NA NA NA NA ...
##  $ date        : Date, format: "2012-10-01" "2012-10-01" ...
##  $ interval    : int  0 5 10 15 20 25 30 35 40 45 ...
##  $ time_minutes: num  0 5 10 15 20 25 30 35 40 45 ...
```

``` r
head(activity[c("steps", "date", "interval", "time_minutes")])
```

```
##   steps       date interval time_minutes
## 1    NA 2012-10-01        0            0
## 2    NA 2012-10-01        5            5
## 3    NA 2012-10-01       10           10
## 4    NA 2012-10-01       15           15
## 5    NA 2012-10-01       20           20
## 6    NA 2012-10-01       25           25
```

The three original variables are `steps` (integer counts, with missing values
coded as `NA`), `date` (read as a `Date`), and `interval` (the five-minute
interval identifier). `time_minutes` is added solely to give the plots an
evenly spaced time axis; the original `interval` column is kept unchanged.

## What is mean total number of steps taken per day?

For this part, missing values are ignored. Eight days have no observations at
all, so they are omitted from the daily totals rather than treated as
zero-step days. Daily totals are computed for the days with observed data.


``` r
daily_steps <- aggregate(
  steps ~ date,
  data = activity,
  FUN = function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
)

daily_steps_valid <- daily_steps[!is.na(daily_steps$steps), ]
nrow(daily_steps_valid)
```

```
## [1] 53
```


``` r
hist_breaks <- seq(0, 22500, by = 2500)

hist(
  daily_steps_valid$steps,
  breaks = hist_breaks,
  xlim = c(0, 22500),
  ylim = c(0, 30),
  col = "steelblue",
  border = "white",
  main = "Total steps per day (observed days)",
  xlab = "Total steps per day",
  ylab = "Number of days"
)
abline(v = mean(daily_steps_valid$steps), col = "#C0392B", lwd = 2)
abline(v = median(daily_steps_valid$steps), col = "#E67E22", lwd = 2, lty = 2)
legend(
  "topright",
  legend = c("Mean", "Median"),
  col = c("#C0392B", "#E67E22"),
  lty = c(1, 2),
  lwd = 2,
  bty = "n"
)
```

<div class="figure" style="text-align: center">
<img src="figure/histogram-observed-1.png" alt="Total number of steps taken per day on days with observed data."  />
<p class="caption">Total number of steps taken per day on days with observed data.</p>
</div>


``` r
mean_observed <- mean(daily_steps_valid$steps)
median_observed <- median(daily_steps_valid$steps)
sd_observed <- sd(daily_steps_valid$steps)

mean_observed
```

```
## [1] 10766.19
```

``` r
median_observed
```

```
## [1] 10765
```

``` r
sd_observed
```

```
## [1] 4269.18
```

Across the 53 days with observed data, the **mean
total number of steps per day is
10,766.19** and the
**median is
10,765**.
The daily totals range from
41 to
21,194 steps.
The most common 2,500-step bin is 10,000-12,500 steps per day, with a
right tail toward the maximum.

## What is the average daily activity pattern?

For each five-minute interval, I average the number of steps over all days on
which that interval was observed (`na.rm = TRUE`). The time-series plot uses
`time_minutes`, ranging from 0 (00:00) to 1435 (23:55), so that the intervals
are equally spaced. The original `interval` value is retained for reporting
the peak.


``` r
interval_profile <- aggregate(
  steps ~ interval + time_minutes,
  data = activity,
  FUN = mean,
  na.rm = TRUE
)
interval_profile <- interval_profile[order(interval_profile$time_minutes), ]

time_ticks <- seq(0, 24 * 60, by = 180)
time_labels <- sprintf("%02d:%02d", time_ticks %/% 60, time_ticks %% 60)

nrow(interval_profile)
```

```
## [1] 288
```

``` r
head(interval_profile, 3)
```

```
##   interval time_minutes     steps
## 1        0            0 1.7169811
## 2        5            5 0.3396226
## 3       10           10 0.1320755
```


``` r
par(mar = c(4.5, 4.5, 2.5, 1))

plot(
  interval_profile$time_minutes,
  interval_profile$steps,
  type = "l",
  col = "#1F618D",
  lwd = 1.8,
  xaxt = "n",
  xlab = "Time of day (five-minute intervals)",
  ylab = "Average number of steps",
  main = "Average daily activity pattern"
)
axis(1, at = time_ticks, labels = time_labels, cex.axis = 0.8)
```

<div class="figure" style="text-align: center">
<img src="figure/daily-pattern-1.png" alt="Average number of steps taken at each five-minute interval across all days."  />
<p class="caption">Average number of steps taken at each five-minute interval across all days.</p>
</div>


``` r
peak_row <- interval_profile[which.max(interval_profile$steps), ]
peak_interval <- peak_row$interval
peak_average <- peak_row$steps

peak_interval
```

```
## [1] 835
```

``` r
peak_average
```

```
## [1] 206.1698
```

The five-minute interval with the largest average number of steps is
**interval 835** (08:35 to 08:39), with an average of
**206.17 steps** across all
days. This is the largest average among all 288 five-minute intervals.

## Imputing missing values

### Counting the missing values


``` r
missing_steps <- sum(is.na(activity$steps))
rows_with_missing <- sum(!complete.cases(activity[c("steps", "date", "interval")]))
pct_missing <- 100 * missing_steps / nrow(activity)
missing_by_date <- as.data.frame(table(date = activity$date[is.na(activity$steps)]))
names(missing_by_date)[2] <- "missing_values"

missing_steps
```

```
## [1] 2304
```

``` r
rows_with_missing
```

```
## [1] 2304
```

``` r
pct_missing
```

```
## [1] 13.11475
```

``` r
colSums(is.na(activity[c("steps", "date", "interval")]))
```

```
##    steps     date interval 
##     2304        0        0
```

``` r
missing_by_date
```

```
##         date missing_values
## 1 2012-10-01            288
## 2 2012-10-08            288
## 3 2012-11-01            288
## 4 2012-11-04            288
## 5 2012-11-09            288
## 6 2012-11-10            288
## 7 2012-11-14            288
## 8 2012-11-30            288
```

**There are 2304 missing values in total**, and 2304
rows contain at least one missing value. This is
13.1% of the 17568
observations. All missing values are in `steps`; `date` and `interval` contain
no missing values. The missing data occur on eight whole days
(2012-10-01, 2012-10-08, 2012-11-01, 2012-11-04, 2012-11-09, 2012-11-10, 2012-11-14, 2012-11-30), each with all 288
five-minute intervals missing.

### Imputation strategy

Because the eight incomplete days are missing in their entirety, a mean for a
given day cannot be calculated. I therefore fill every missing `steps` value
with the **mean number of steps for the same five-minute interval across all
days on which it was observed**. This preserves the shape of the daily
activity profile and does not introduce extreme values. The interval means
are not rounded, so an imputed count can be fractional.


``` r
interval_means <- aggregate(
  steps ~ interval,
  data = activity,
  FUN = mean,
  na.rm = TRUE
)

imputed_activity <- activity
missing_idx <- is.na(imputed_activity$steps)
imputed_activity$steps[missing_idx] <-
  interval_means$steps[match(
    imputed_activity$interval[missing_idx],
    interval_means$interval
  )]

sum(is.na(imputed_activity$steps))
```

```
## [1] 0
```

``` r
head(
  data.frame(
    date = imputed_activity$date[missing_idx],
    interval = imputed_activity$interval[missing_idx],
    imputed_steps = imputed_activity$steps[missing_idx]
  ),
  5
)
```

```
##         date interval imputed_steps
## 1 2012-10-01        0     1.7169811
## 2 2012-10-01        5     0.3396226
## 3 2012-10-01       10     0.1320755
## 4 2012-10-01       15     0.1509434
## 5 2012-10-01       20     0.0754717
```

After imputation, the new dataset has 0
missing step counts. For example, the first few missing entries on 2012-10-01
are replaced by the corresponding interval averages shown above.

### Daily totals after imputation


``` r
imputed_daily_steps <- aggregate(
  steps ~ date,
  data = imputed_activity,
  FUN = sum
)

nrow(imputed_daily_steps)
```

```
## [1] 61
```


``` r
mean_imputed <- mean(imputed_daily_steps$steps)
median_imputed <- median(imputed_daily_steps$steps)
sd_imputed <- sd(imputed_daily_steps$steps)

data.frame(
  dataset = c("Observed days", "After imputation"),
  days = c(nrow(daily_steps_valid), nrow(imputed_daily_steps)),
  mean = c(mean_observed, mean_imputed),
  median = c(median_observed, median_imputed),
  sd = c(sd_observed, sd_imputed)
)
```

```
##            dataset days     mean   median       sd
## 1    Observed days   53 10766.19 10765.00 4269.180
## 2 After imputation   61 10766.19 10766.19 3974.391
```


``` r
hist(
  imputed_daily_steps$steps,
  breaks = hist_breaks,
  xlim = c(0, 22500),
  ylim = c(0, 30),
  col = "steelblue",
  border = "white",
  main = "Total steps per day (after imputation)",
  xlab = "Total steps per day",
  ylab = "Number of days"
)
abline(v = mean_imputed, col = "#C0392B", lwd = 2)
abline(v = median_imputed, col = "#E67E22", lwd = 2, lty = 2)
legend(
  "topright",
  legend = c("Mean", "Median"),
  col = c("#C0392B", "#E67E22"),
  lty = c(1, 2),
  lwd = 2,
  bty = "n"
)
```

<div class="figure" style="text-align: center">
<img src="figure/histogram-imputed-1.png" alt="Total number of steps taken per day after interval-mean imputation."  />
<p class="caption">Total number of steps taken per day after interval-mean imputation.</p>
</div>

After imputation, the **mean is
10,766.19 steps per
day** (a difference of
0.00 from the
first part) and the **median is
10,766.19**
(an increase of
1.19).
The standard deviation decreases from
4,269.18 to
3,974.39.

The eight imputed days each total 10,766.19 steps, which is the mean of the
observed daily totals. Consequently, the mean is unchanged. All eight fall in
the 10,000-12,500 bin, increasing its count from 18 to 26 days, while the
other bins are unchanged. Imputation therefore makes the middle of the
distribution more pronounced, raises the median slightly, and narrows the
spread; it adds no new extreme days.

## Are there differences in activity patterns between weekdays and weekends?

I use the imputed dataset for this comparison. Dates that fall on Saturday or
Sunday are classified as `weekend`; the remaining dates are classified as
`weekday`.


``` r
imputed_activity$day_type <- factor(
  ifelse(
    weekdays(imputed_activity$date) %in% c("Saturday", "Sunday"),
    "weekend",
    "weekday"
  ),
  levels = c("weekday", "weekend")
)

table(imputed_activity$day_type)
```

```
## 
## weekday weekend 
##   12960    4608
```


``` r
day_type_profile <- aggregate(
  steps ~ day_type + interval + time_minutes,
  data = imputed_activity,
  FUN = mean
)
day_type_profile <- day_type_profile[order(day_type_profile$day_type, day_type_profile$time_minutes), ]

nrow(day_type_profile)
```

```
## [1] 576
```

``` r
head(day_type_profile, 3)
```

```
##   day_type interval time_minutes     steps
## 1  weekday        0            0 2.2511530
## 3  weekday        5            5 0.4452830
## 5  weekday       10           10 0.1731656
```


``` r
print(
  xyplot(
    steps ~ time_minutes | day_type,
    data = day_type_profile,
    type = "l",
    layout = c(1, 2),
    as.table = TRUE,
    xlab = "Time of day (five-minute intervals)",
    ylab = "Average number of steps",
    main = "Weekday and weekend activity patterns",
    scales = list(
      x = list(at = time_ticks, labels = time_labels, cex = 0.75),
      y = list(relation = "same")
    ),
    col = "#1F618D",
    lwd = 1.5
  )
)
```

<div class="figure" style="text-align: center">
<img src="figure/weekend-panel-1.png" alt="Average number of steps by five-minute interval on weekdays and weekends after imputation."  />
<p class="caption">Average number of steps by five-minute interval on weekdays and weekends after imputation.</p>
</div>


``` r
type_means <- aggregate(steps ~ day_type, data = day_type_profile, FUN = mean)
type_peaks <- do.call(
  rbind,
  lapply(
    split(day_type_profile, day_type_profile$day_type),
    function(d) d[which.max(d$steps), ]
  )
)

type_means
```

```
##   day_type    steps
## 1  weekday 35.61058
## 2  weekend 42.36640
```

``` r
type_peaks[c("day_type", "interval", "steps")]
```

```
##         day_type interval    steps
## weekday  weekday      835 230.3782
## weekend  weekend      915 166.6392
```

Yes, the patterns differ. The mean of the five-minute averages is
35.61
steps per interval on weekdays and
42.37
on weekends, so activity is higher on average on weekends. The weekday curve
has a sharp morning peak at interval
835 (08:35), averaging
230.38
steps, whereas the weekend curve peaks later at interval
915 (09:15) with
166.64
steps and has more sustained activity through the middle of the day. Thus
weekdays show a concentrated early-morning peak, while weekend activity is
more evenly spread across the day.

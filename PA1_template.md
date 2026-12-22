---
title: "Reproducible Research: Peer Assessment 1"
output: 
  html_document:
    keep_md: true
---


```r
knitr::opts_chunk$set(echo = TRUE, fig.path = "figure/", fig.width = 8, fig.height = 5)
library(ggplot2)
options(scipen = 999)
```

This report analyses two months (October and November 2012) of step counts from
one anonymous person, recorded in 5-minute intervals by an activity monitor.

## Loading and preprocessing the data

The zipped data ships with this repository, so the code reads it directly from
`activity.zip`.


```r
activity <- read.csv(unz("activity.zip", "activity.csv"),
                     colClasses = c("integer", "character", "integer"))
activity$date <- as.Date(activity$date)
str(activity)
```

```
## 'data.frame':	17568 obs. of  3 variables:
##  $ steps   : int  NA NA NA NA NA NA NA NA NA NA ...
##  $ date    : Date, format: "2012-10-01" "2012-10-01" ...
##  $ interval: int  0 5 10 15 20 25 30 35 40 45 ...
```

The `interval` identifier is a clock time written as a number: 835 means 08:35.
It therefore jumps from 55 to 100 at each hour. Plotting it directly would leave
a gap every hour, so I also compute the minutes since midnight and use those for
the x-axis, labelled as clock times.


```r
activity$minute <- (activity$interval %/% 100) * 60 + activity$interval %% 100

clock_axis <- scale_x_continuous(
  breaks = seq(0, 1440, by = 240),
  labels = sprintf("%02d:00", seq(0, 24, by = 4))
)
```

## What is mean total number of steps taken per day?

Missing values are ignored here. The formula interface of `aggregate()` drops
rows with `NA`, so a day with no data at all is left out instead of being
counted as a day with 0 steps.


```r
daily <- aggregate(steps ~ date, data = activity, FUN = sum)
head(daily)
```

```
##         date steps
## 1 2012-10-02   126
## 2 2012-10-03 11352
## 3 2012-10-04 12116
## 4 2012-10-05 13294
## 5 2012-10-06 15420
## 6 2012-10-07 11015
```

```r
nrow(daily)
```

```
## [1] 53
```


```r
ggplot(daily, aes(steps)) +
  geom_histogram(binwidth = 2500, boundary = 0, fill = "steelblue", colour = "white") +
  labs(title = "Total steps per day (missing values ignored)",
       x = "Total steps in a day", y = "Number of days") +
  theme_bw()
```

![](figure/histogram-daily-steps-1.png)<!-- -->


```r
mean_daily <- mean(daily$steps)
median_daily <- median(daily$steps)
c(mean = mean_daily, median = median_daily)
```

```
##     mean   median 
## 10766.19 10765.00
```

The mean is **10766.19** steps per day and the median is
**10765** steps per day.

## What is the average daily activity pattern?


```r
pattern <- aggregate(steps ~ interval + minute, data = activity, FUN = mean)

ggplot(pattern, aes(minute, steps)) +
  geom_line(colour = "steelblue") +
  clock_axis +
  labs(title = "Average steps in each 5-minute interval, across all days",
       x = "5-minute interval (time of day)", y = "Average number of steps") +
  theme_bw()
```

![](figure/average-pattern-1.png)<!-- -->


```r
busiest <- pattern[which.max(pattern$steps), ]
busiest
```

```
##     interval minute    steps
## 104      835    515 206.1698
```

On average, interval **835** (the five minutes starting at
08:35)
contains the most steps, with a mean of 206.17.

## Imputing missing values

### How many values are missing?


```r
n_missing <- sum(!complete.cases(activity))
n_missing
```

```
## [1] 2304
```

```r
colSums(is.na(activity))
```

```
##    steps     date interval   minute 
##     2304        0        0        0
```

```r
table(table(activity$date[is.na(activity$steps)]))
```

```
## 
## 288 
##   8
```

There are **2304** rows with missing values, all in `steps`. The last
table shows that they fall on 8 days that each lack all 288 intervals. No day is
only partly missing.

### Strategy

Because the missing days have no data at all, a mean or median for that day
cannot be calculated. Instead, I replace each missing value with **the mean for
that 5-minute interval across all the other days**, which keeps the daily pattern.


```r
interval_mean <- pattern$steps[match(activity$interval, pattern$interval)]

activity_filled <- activity
activity_filled$steps <- ifelse(is.na(activity$steps), interval_mean, activity$steps)

sum(is.na(activity_filled$steps))
```

```
## [1] 0
```

```r
dim(activity_filled)
```

```
## [1] 17568     4
```

### Total steps per day after imputing


```r
daily_filled <- aggregate(steps ~ date, data = activity_filled, FUN = sum)

ggplot(daily_filled, aes(steps)) +
  geom_histogram(binwidth = 2500, boundary = 0, fill = "darkorange", colour = "white") +
  labs(title = "Total steps per day (missing values imputed)",
       x = "Total steps in a day", y = "Number of days") +
  theme_bw()
```

![](figure/histogram-daily-steps-imputed-1.png)<!-- -->


```r
comparison <- data.frame(
  data   = c("missing ignored", "missing imputed"),
  days   = c(nrow(daily), nrow(daily_filled)),
  mean   = c(mean(daily$steps), mean(daily_filled$steps)),
  median = c(median(daily$steps), median(daily_filled$steps)),
  sd     = c(sd(daily$steps), sd(daily_filled$steps))
)
knitr::kable(comparison, digits = 2)
```



|data            | days|     mean|   median|      sd|
|:---------------|----:|--------:|--------:|-------:|
|missing ignored |   53| 10766.19| 10765.00| 4269.18|
|missing imputed |   61| 10766.19| 10766.19| 3974.39|

**Do the values differ?** The mean is unchanged at
10766.19. The median moves only slightly,
from 10765 to 10766.19, and is
now equal to the mean.

**What is the impact?** Each of the 8 missing days receives the same total, which
is the average day. This adds 8 days to the middle bar of the histogram and
leaves the other bars as they were. The centre hardly changes, but the
distribution looks less variable than the observed data: the standard deviation
falls from 4269 to
3974.

## Are there differences in activity patterns between weekdays and weekends?

`weekdays()` returns day names in the computer's own language, so comparing them
with "Saturday" can fail on a non-English system. I use the day number instead
(0 = Sunday, 6 = Saturday), which gives the same result everywhere.


```r
day_number <- as.POSIXlt(activity_filled$date)$wday
activity_filled$day_type <- factor(ifelse(day_number %in% c(0, 6), "weekend", "weekday"),
                                   levels = c("weekday", "weekend"))
table(activity_filled$day_type) / 288   # number of days of each type
```

```
## 
## weekday weekend 
##      45      16
```


```r
pattern_type <- aggregate(steps ~ minute + day_type, data = activity_filled, FUN = mean)

ggplot(pattern_type, aes(minute, steps)) +
  geom_line(colour = "steelblue") +
  facet_wrap(~ day_type, ncol = 1) +
  clock_axis +
  labs(title = "Average steps in each 5-minute interval, by type of day",
       x = "5-minute interval (time of day)", y = "Average number of steps") +
  theme_bw()
```

![](figure/weekday-weekend-panel-1.png)<!-- -->


```r
aggregate(steps ~ day_type, data = pattern_type, FUN = max)   # height of the peak
```

```
##   day_type    steps
## 1  weekday 230.3782
## 2  weekend 166.6392
```

```r
aggregate(steps ~ day_type, data = pattern_type, FUN = sum)   # average daily total
```

```
##   day_type    steps
## 1  weekday 10255.85
## 2  weekend 12201.52
```

Yes, the patterns differ. On weekdays, activity starts earlier and has one sharp
morning peak, followed by a quieter day. On weekends, it starts later, the
morning peak is lower, and steps are spread more evenly through the afternoon.
The average daily total is also higher on weekends.

## Session information


```r
sessionInfo()
```

```
## R version 4.3.3 (2024-02-29)
## Platform: x86_64-pc-linux-gnu (64-bit)
## Running under: Ubuntu 24.04.5 LTS
## 
## Matrix products: default
## BLAS:   /usr/lib/x86_64-linux-gnu/blas/libblas.so.3.12.0 
## LAPACK: /usr/lib/x86_64-linux-gnu/lapack/liblapack.so.3.12.0
## 
## locale:
##  [1] LC_CTYPE=C.UTF-8       LC_NUMERIC=C           LC_TIME=C.UTF-8       
##  [4] LC_COLLATE=C.UTF-8     LC_MONETARY=C.UTF-8    LC_MESSAGES=C.UTF-8   
##  [7] LC_PAPER=C.UTF-8       LC_NAME=C              LC_ADDRESS=C          
## [10] LC_TELEPHONE=C         LC_MEASUREMENT=C.UTF-8 LC_IDENTIFICATION=C   
## 
## time zone: Asia/Saigon
## tzcode source: system (glibc)
## 
## attached base packages:
## [1] stats     graphics  grDevices utils     datasets  methods   base     
## 
## other attached packages:
## [1] ggplot2_3.4.4
## 
## loaded via a namespace (and not attached):
##  [1] vctrs_0.6.5      cli_3.6.2        knitr_1.45       rlang_1.1.3     
##  [5] xfun_0.41        highr_0.10       jsonlite_1.8.8   labeling_0.4.3  
##  [9] glue_1.7.0       colorspace_2.1-0 htmltools_0.5.7  sass_0.4.8      
## [13] scales_1.3.0     fansi_1.0.5      rmarkdown_2.25   grid_4.3.3      
## [17] evaluate_0.23    munsell_0.5.0    jquerylib_0.1.4  tibble_3.2.1    
## [21] fastmap_1.1.1    yaml_2.3.8       lifecycle_1.0.4  compiler_4.3.3  
## [25] pkgconfig_2.0.3  farver_2.1.1     digest_0.6.34    R6_2.5.1        
## [29] utf8_1.2.4       pillar_1.9.0     magrittr_2.0.3   bslib_0.6.1     
## [33] withr_2.5.0      tools_4.3.3      gtable_0.3.4     cachem_1.0.8
```

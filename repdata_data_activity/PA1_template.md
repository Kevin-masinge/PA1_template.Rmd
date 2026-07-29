---
title: "Reproducible Research: Peer Assessment 1"
author: "Kevin Masinge"
output: html_document
---

## Loading and preprocessing the data


``` r
activity <- read.csv("activity.csv")

activity$date <- as.Date(activity$date)

str(activity)
```

```
## 'data.frame':	17568 obs. of  3 variables:
##  $ steps   : int  NA NA NA NA NA NA NA NA NA NA ...
##  $ date    : Date, format:  ...
##  $ interval: int  0 5 10 15 20 25 30 35 40 45 ...
```

``` r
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
summary(activity)
```

```
##      steps             date           
##  Min.   :  0.00   Min.   :2012-10-01  
##  1st Qu.:  0.00   1st Qu.:2012-10-16  
##  Median :  0.00   Median :2012-10-31  
##  Mean   : 37.38   Mean   :2012-10-31  
##  3rd Qu.: 12.00   3rd Qu.:2012-11-15  
##  Max.   :806.00   Max.   :2012-11-30  
##  NAs    :2304                         
##     interval     
##  Min.   :   0.0  
##  1st Qu.: 588.8  
##  Median :1177.5  
##  Mean   :1177.5  
##  3rd Qu.:1766.2  
##  Max.   :2355.0  
## 
```

The dataset was loaded using `read.csv()`. The `date` variable was converted into a Date format so that date-based calculations could be performed correctly.

## What is the mean total number of steps taken per day?

For this part of the assignment, missing values are ignored.


``` r
steps_per_day <- aggregate(steps ~ date, data = activity, sum, na.rm = TRUE)

head(steps_per_day)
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

### Histogram of total number of steps taken each day


``` r
hist(
  steps_per_day$steps,
  main = "Total Number of Steps Taken Each Day",
  xlab = "Total Steps per Day",
  col = "lightblue",
  border = "black"
)
```

![plot of chunk unnamed-chunk-3](figure/unnamed-chunk-3-1.png)

### Mean and median total number of steps taken per day


``` r
mean_steps <- mean(steps_per_day$steps)
median_steps <- median(steps_per_day$steps)

mean_steps
```

```
## [1] 10766.19
```

``` r
median_steps
```

```
## [1] 10765
```

The mean total number of steps taken per day is approximately 1.076619 &times; 10<sup>4</sup>.  
The median total number of steps taken per day is 10765.

## What is the average daily activity pattern?


``` r
average_interval <- aggregate(steps ~ interval, data = activity, mean, na.rm = TRUE)

head(average_interval)
```

```
##   interval     steps
## 1        0 1.7169811
## 2        5 0.3396226
## 3       10 0.1320755
## 4       15 0.1509434
## 5       20 0.0754717
## 6       25 2.0943396
```

### Time series plot of average steps by interval


``` r
plot(
  average_interval$interval,
  average_interval$steps,
  type = "l",
  main = "Average Daily Activity Pattern",
  xlab = "5-minute Interval",
  ylab = "Average Number of Steps"
)
```

![plot of chunk unnamed-chunk-6](figure/unnamed-chunk-6-1.png)

### Interval with the maximum average number of steps


``` r
max_interval <- average_interval[which.max(average_interval$steps), ]

max_interval
```

```
##     interval    steps
## 104      835 206.1698
```

The 5-minute interval that contains the maximum average number of steps is interval 835.

## Imputing missing values

### Total number of missing values


``` r
missing_values <- sum(is.na(activity$steps))

missing_values
```

```
## [1] 2304
```

There are 2304 missing values in the `steps` variable.

### Strategy for imputing missing values

The strategy used to fill in missing values is to replace each missing value with the mean number of steps for that same 5-minute interval. This approach is suitable because activity levels are likely to vary by time of day.


``` r
activity_imputed <- activity

for (i in 1:nrow(activity_imputed)) {
  if (is.na(activity_imputed$steps[i])) {
    interval_value <- activity_imputed$interval[i]
    replacement_value <- average_interval$steps[average_interval$interval == interval_value]
    activity_imputed$steps[i] <- replacement_value
  }
}

sum(is.na(activity_imputed$steps))
```

```
## [1] 0
```

The result confirms that there are no missing values remaining in the imputed dataset.

### Histogram after missing values are imputed


``` r
steps_per_day_imputed <- aggregate(steps ~ date, data = activity_imputed, sum)

hist(
  steps_per_day_imputed$steps,
  main = "Total Number of Steps Taken Each Day After Imputation",
  xlab = "Total Steps per Day",
  col = "lightgreen",
  border = "black"
)
```

![plot of chunk unnamed-chunk-10](figure/unnamed-chunk-10-1.png)

### Mean and median after imputation


``` r
mean_steps_imputed <- mean(steps_per_day_imputed$steps)
median_steps_imputed <- median(steps_per_day_imputed$steps)

mean_steps_imputed
```

```
## [1] 10766.19
```

``` r
median_steps_imputed
```

```
## [1] 10766.19
```

After imputing missing values, the mean total number of steps per day is approximately 1.076619 &times; 10<sup>4</sup>.  
The median total number of steps per day is approximately 1.076619 &times; 10<sup>4</sup>.

The values are very similar to the original estimates. The mean remains almost the same, while the median changes slightly. The main impact of imputing missing data is that it creates a complete dataset and includes days with missing observations in the analysis.

## Are there differences in activity patterns between weekdays and weekends?


``` r
activity_imputed$day_type <- ifelse(
  weekdays(activity_imputed$date) %in% c("Saturday", "Sunday"),
  "weekend",
  "weekday"
)

activity_imputed$day_type <- factor(activity_imputed$day_type, levels = c("weekday", "weekend"))

head(activity_imputed)
```

```
##       steps       date interval day_type
## 1 1.7169811 2012-10-01        0  weekday
## 2 0.3396226 2012-10-01        5  weekday
## 3 0.1320755 2012-10-01       10  weekday
## 4 0.1509434 2012-10-01       15  weekday
## 5 0.0754717 2012-10-01       20  weekday
## 6 2.0943396 2012-10-01       25  weekday
```

### Panel plot comparing weekdays and weekends


``` r
library(lattice)

average_day_type <- aggregate(
  steps ~ interval + day_type,
  data = activity_imputed,
  mean
)

xyplot(
  steps ~ interval | day_type,
  data = average_day_type,
  type = "l",
  layout = c(1, 2),
  xlab = "5-minute Interval",
  ylab = "Average Number of Steps",
  main = "Average Activity Patterns: Weekday vs Weekend"
)
```

![plot of chunk unnamed-chunk-13](figure/unnamed-chunk-13-1.png)

The panel plot compares the average activity pattern for weekdays and weekends. It shows how the average number of steps varies across the 5-minute intervals for each type of day.

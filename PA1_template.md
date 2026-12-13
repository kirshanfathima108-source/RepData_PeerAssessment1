---
title: "Reproducible Research: Peer Assessment 1"
output: html_document
---

## Loading and preprocessing the data


```r
if (!file.exists("activity.csv")) unzip("activity.zip")
activity <- read.csv("activity.csv", stringsAsFactors = FALSE)
activity$date <- as.Date(activity$date)
str(activity)
```

```
## 'data.frame':	17568 obs. of  3 variables:
##  $ steps   : int  NA NA NA NA NA NA NA NA NA NA ...
##  $ date    : Date, format: "2012-10-01" ...
##  $ interval: int  0 5 10 15 20 25 30 35 40 45 ...
```

## What is the mean total number of steps taken per day?


```r
daily_total <- tapply(activity$steps, activity$date, sum)
hist(daily_total, breaks = 20, col = "steelblue", main = "Total steps per day", xlab = "Total steps per day")
```

![plot of chunk unnamed-chunk-2](figure/unnamed-chunk-2-1.png)

Mean and median of the total steps per day (missing values ignored):


```r
mean(daily_total, na.rm = TRUE)
```

```
## [1] 10766.19
```

```r
median(daily_total, na.rm = TRUE)
```

```
## [1] 10765
```

## What is the average daily activity pattern?


```r
avg_interval <- tapply(activity$steps, activity$interval, mean, na.rm = TRUE)
plot(as.numeric(names(avg_interval)), avg_interval, type = "l", col = "darkgreen", main = "Average steps per 5-minute interval", xlab = "5-minute interval", ylab = "Average number of steps")
```

![plot of chunk unnamed-chunk-4](figure/unnamed-chunk-4-1.png)

The 5-minute interval with the maximum average number of steps, and that maximum:


```r
names(which.max(avg_interval))
```

```
## [1] "835"
```

```r
max(avg_interval)
```

```
## [1] 206.1698
```

## Imputing missing values

Total number of rows with missing values (NA):


```r
sum(is.na(activity$steps))
```

```
## [1] 2304
```

**Strategy:** each missing value is replaced by the mean of the same 5-minute interval across all days.


```r
activity_filled <- activity
na_rows <- is.na(activity_filled$steps)
activity_filled$steps[na_rows] <- avg_interval[as.character(activity_filled$interval[na_rows])]
sum(is.na(activity_filled$steps))
```

```
## [1] 0
```


```r
daily_total_filled <- tapply(activity_filled$steps, activity_filled$date, sum)
hist(daily_total_filled, breaks = 20, col = "orange", main = "Total steps per day (after imputing)", xlab = "Total steps per day")
```

![plot of chunk unnamed-chunk-8](figure/unnamed-chunk-8-1.png)

```r
mean(daily_total_filled)
```

```
## [1] 10766.19
```

```r
median(daily_total_filled)
```

```
## [1] 10766.19
```

After imputing, the mean stays the same as before and the median becomes equal to the mean. The missing values were whole days, and filling them with average values puts those days exactly at the average. Imputing increases the total number of steps and makes the middle bar of the histogram taller.

## Are there differences in activity patterns between weekdays and weekends?


```r
activity_filled$daytype <- factor(ifelse(as.POSIXlt(activity_filled$date)$wday %in% c(0, 6), "weekend", "weekday"), levels = c("weekday", "weekend"))
table(activity_filled$daytype)
```

```
## 
## weekday weekend 
##   12960    4608
```


```r
par(mfrow = c(2, 1), mar = c(4, 4, 2, 1))
for (type in c("weekend", "weekday")) {
  d <- activity_filled[activity_filled$daytype == type, ]
  avg <- tapply(d$steps, d$interval, mean)
  plot(as.numeric(names(avg)), avg, type = "l", col = "blue", main = type, xlab = "Interval", ylab = "Number of steps", ylim = c(0, 250))
}
```

![plot of chunk unnamed-chunk-10](figure/unnamed-chunk-10-1.png)

**Conclusion:** On weekdays there is a big peak in the morning and less movement for the rest of the day. On weekends the activity is spread more evenly through the day.

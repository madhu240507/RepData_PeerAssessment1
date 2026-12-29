---
title: "Reproducible Research: Peer Assessment 1"
output: 
  html_document:
    keep_md: true
---


## Loading and preprocessing the data

```r
if (!file.exists("activity.csv")) {
    unzip("activity.zip")
}
activity <- read.csv("activity.csv")
activity$date <- as.Date(activity$date)
str(activity)
```

```
## 'data.frame':	17568 obs. of  3 variables:
##  $ steps   : int  NA NA NA NA NA NA NA NA NA NA ...
##  $ date    : Date, format: "2012-10-01" ...
##  $ interval: int  0 5 10 15 20 25 30 35 40 45 ...
```


## What is mean total number of steps taken per day?
Missing values are ignored in this part.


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
hist(daily$steps, breaks = 20,
     main = "Total steps taken each day",
     xlab = "Steps per day")
```

![plot of chunk histogram](figure/histogram-1.png)


```r
mean_steps <- mean(daily$steps)
median_steps <- median(daily$steps)
mean_steps
```

```
## [1] 10766.19
```

```r
median_steps
```

```
## [1] 10765
```

The mean total number of steps per day is 10766.19
and the median is 10765.


## What is the average daily activity pattern?

```r
pattern <- aggregate(steps ~ interval, data = activity, FUN = mean)
```


```r
plot(pattern$interval, pattern$steps, type = "l",
     main = "Average daily activity pattern",
     xlab = "5-minute interval",
     ylab = "Average number of steps")
```

![plot of chunk time-series](figure/time-series-1.png)


```r
max_interval <- pattern$interval[which.max(pattern$steps)]
max_interval
```

```
## [1] 835
```

The 5-minute interval with the highest average number of steps is 835.


## Imputing missing values

```r
sum(is.na(activity$steps))
```

```
## [1] 2304
```

Strategy: each missing value is replaced with the mean for that 5-minute interval across all days.


```r
filled <- activity
missing <- is.na(filled$steps)
filled$steps[missing] <- pattern$steps[match(filled$interval[missing], pattern$interval)]
sum(is.na(filled$steps))
```

```
## [1] 0
```


```r
daily_filled <- aggregate(steps ~ date, data = filled, FUN = sum)
hist(daily_filled$steps, breaks = 20,
     main = "Total steps per day (missing values filled)",
     xlab = "Steps per day")
```

![plot of chunk histogram-filled](figure/histogram-filled-1.png)

```r
mean(daily_filled$steps)
```

```
## [1] 10766.19
```

```r
median(daily_filled$steps)
```

```
## [1] 10766.19
```

After imputing, the mean is unchanged and the median rises slightly to equal the mean. The total number of steps across all days increases, and more days fall in the centre of the histogram.


## Are there differences in activity patterns between weekdays and weekends?

```r
day_name <- weekdays(filled$date)
filled$daytype <- factor(ifelse(day_name %in% c("Saturday", "Sunday"),
                                "weekend", "weekday"))
table(filled$daytype)
```

```
## 
## weekday weekend 
##   12960    4608
```


```r
library(lattice)
by_type <- aggregate(steps ~ interval + daytype, data = filled, FUN = mean)
xyplot(steps ~ interval | daytype, data = by_type, type = "l",
       layout = c(1, 2),
       xlab = "Interval", ylab = "Number of steps")
```

![plot of chunk panel-plot](figure/panel-plot-1.png)

On weekdays there is a sharp peak in the morning. On weekends, activity is spread more evenly through the day.

# Advent of Code Day 1
# Part 1

## Read in the file
fileName<-"Data/day01.txt"
data<-read.table(fileName,col.names=c("IDs"))

## Get the unique IDs
uniq<-unique(data)

## Count the number of times each ID was present
countuniq<-sapply(1:nrow(uniq),function(i){sum(data$IDs==uniq$IDs[i])})

## find the most common ID
maxn<-max(countuniq)
maxi<-which(countuniq==maxn)[1]
max1<-uniq$IDs[maxi]
countuniq[maxi]<-0
## find the 2nd most common ID
maxn<-max(countuniq)
maxi<-which(countuniq==maxn)[1]
max2<-uniq$IDs[maxi]
countuniq[maxi]<-0
## find the 3rd most common ID
maxn<-max(countuniq)
maxi<-which(countuniq==maxn)[1]
max3<-uniq$IDs[maxi]
countuniq[maxi]<-0

## calculate the result
result<-max1*max2*max3

## Read out the result
result

####################################################
#Part 2

## Count the number of times each ID was present
countuniq<-sapply(1:nrow(uniq),function(i){sum(data$IDs==uniq$IDs[i])})

## find the least common ID
minn<-min(countuniq)
mini<-which(countuniq==minn)[1]
min1<-uniq$IDs[mini]
countuniq[mini]<-max(countuniq)+1
## find the 2nd least common ID
minn<-min(countuniq)
mini<-which(countuniq==minn)[1]
min2<-uniq$IDs[mini]
countuniq[mini]<-max(countuniq)+1
## find the 3rd least common ID
minn<-min(countuniq)
mini<-which(countuniq==minn)[1]
min3<-uniq$IDs[mini]
countuniq[mini]<-max(countuniq)+1


## calculate the result
result<-min1*min2*min3

## Read out the result
result

#460099648 too high
# Advent of Code Day 4
# Part 1

## Read in the file
fileName<-"Data/day04.txt"
data<-read.table(fileName,col.names=c("barcodes"))

result<-0

for (i in 1:nrow(data)){
  barcode<-unlist(strsplit(data$barcodes[i],""))
  for(k in 1:length(barcode)){
    pass<-T
    for (x in 1:k){
      testindex<-seq(from=x,to=length(barcode),by=k)
      testbarcode<-barcode[testindex]
      if(sum(testbarcode=="?")!=length(testbarcode)){
        notq<-which(testbarcode!="?")
        if(sum(testbarcode[notq]==testbarcode[notq][1])!=length(notq)){
          pass<-F
          break
        }
      }
    }
    if(pass==T){
      break
    }
  }
  result<-result+k
  print.default(k)
}

result

###########################################
## part 2

result<-0

## Put all barcodes together
barcode<-NULL
for (i in 1:nrow(data)){
  barcode<-c(barcode,unlist(strsplit(data$barcodes[i],"")))
}
  
  
for(k in 1:length(barcode)){
  pass<-T
  for (x in 1:k){
    testindex<-seq(from=x,to=length(barcode),by=k)
    testbarcode<-barcode[testindex]
    if(sum(testbarcode=="?")!=length(testbarcode)){
      notq<-which(testbarcode!="?")
      if(sum(testbarcode[notq]==testbarcode[notq][1])!=length(notq)){
        pass<-F
        break
      }
    }
  }
  if(pass==T){
    break
  }
}
result<-k

result
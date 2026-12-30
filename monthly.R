draw_month <- function(file, times, cities, date, method, anchor) {
  dates <- month_dates(date)
  stopifnot(nrow(times)==length(dates),all(is.finite(times)))
  png(file,width=2400,height=3000,res=200,bg="white")
  on.exit(dev.off())
  par(mar=rep(0,4),xaxs="i",yaxs="i",family="sans")
  plot.new()
  plot.window(c(0,120),c(150,0))
  ink <- "#123f39"
  gold <- "#ffdb92"
  block <- function(x,y,w,h,color) rect(x,y,x+w,y+h,col=color,border=NA)
  label <- function(x,y,s,size=1,color=ink,bold=FALSE,left=FALSE,width=Inf) {
    font <- ifelse(bold,2,1)
    scale <- min(size,width/max(strwidth(s,font=font)))
    text(x,y,s,cex=scale,col=color,font=font,adj=c(if(left) 0 else .5,.5))
  }
  block(0,0,120,21,ink)
  block(0,21,120,.35,gold)
  label(4,4,"A D H A A N     /     ALIGNED PRAYER TIMES",.92,gold,TRUE,TRUE)
  label(4,10,format(date,"%B %Y"),2.4,"white",TRUE,TRUE,86)
  label(4,17,cities[1],1.45,"white",TRUE,TRUE,95)
  symbols(c(109,111),c(10,8.5),circles=c(6,5.5),inches=FALSE,
          bg=c(gold,ink),fg=NA,add=TRUE)
  label(4,25,paste("Reference city  · ",cities[2]),1,ink,TRUE,TRUE,74)
  label(96,25,paste("Aligned by",anchor),1,ink,TRUE)
  label(4,28.5,paste("Calculation method  · ",names(methods)[match(method,methods)]),.92,ink,FALSE,TRUE,111)
  x <- seq(20,111, length.out=11)
  selected <- match(anchor,events)
  height <- 105/length(dates)
  block(4,31,112,5,ink)
  block(x[selected]-4.55,31,9.1,5,"#237868")
  label(9.7,33.5,"Date",.85,"white",TRUE)
  headers <- c(events[1:8],"1st third","Midnight","Last third")
  label(x,33.5,headers,.86,"white",TRUE,width=8.5)
  for(i in seq_along(dates)) {
    top <- 36+(i-1)*height
    y <- top+height/2
    if(i%%2) block(4,top,112,height,"#f0f5f2")
    block(x[selected]-4.55,top,9.1,height,if(i%%2) "#cce8df" else "#def1e9")
    label(9.7,y,format(dates[i],"%d %a"),.85,ink,TRUE,width=10)
    values <- times[i,events]
    label(x,y,clock_text(values%%1440),.94,ink,events==anchor)
    offset <- values%/%1440
    if(any(offset!=0)) {
      j <- which(offset!=0)
      label(x[j]+3,y-.68,sprintf("%+d",offset[j]),.52,"#965615",TRUE)
    }
  }
  block(4,141,112,.12,ink)
  label(4,145,"Local clock   ·   +1 next day   /   −1 previous day",.88,ink,FALSE,TRUE)
  label(95,145,"Prayer times from AlAdhan",.85,ink,TRUE)
  label(4,148,"Alignment adapted from the adhan R package by Ali Oghabian   ·   github.com/gacatag/adhan",
        .82,ink,FALSE,TRUE,112)
}

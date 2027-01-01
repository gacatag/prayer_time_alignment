source("app.R")
fetch_day <- function(city,date,method) {
  minutes <- setNames(c(330,340,418,743,927,1069,1086,1130,1332,1463,1595),events)
  if (city=="Helsinki") minutes <- minutes + c(61,61,147,30,-133,-148,-123,-77,-50,0,49)
  list(minutes=minutes,zone=city)
}
stopifnot(identical(clock_text(c(-5,1445)),c("23:55 (-1d)","00:05 (+1d)")))
testServer(server,{
  session$setInputs(ready="2026-12-30",date=as.Date("2026-12-30"),local=list(label="Helsinki",query="Helsinki"),
                    reference=list(label="Mecca",query="Mecca"),anchor="Dhuhr",method="7")
  stopifnot(grepl("06:10",output$schedule$html,fixed=TRUE))
  for (event in events[1:8]) {
    session$setInputs(anchor=event)
    x <- align_times(home()$minutes,away()$minutes,event)
    stopifnot(x[event]==home()$minutes[event],all(diff(x)==diff(away()$minutes)),
              grepl(paste0(event,"\n"),output$schedule$html,fixed=TRUE))
  }
})

stopifnot(length(month_dates(as.Date("2024-02-15")))==29,
          length(month_dates(as.Date("2025-02-15")))==28)
fetch_month <- function(city,dates,method) {
  lapply(seq_along(dates),function(i) {
    fetch_day(city,dates[i],method)$minutes + if(city=="Helsinki") i else -i
  })
}
testServer(server,{
  session$setInputs(ready="2024-02-15",date=as.Date("2024-02-15"),local=list(label="Helsinki",query="Helsinki"),
                    reference=list(label="Mecca",query="Mecca"),anchor="Asr",method="7")
  result <- monthly_times(c("Helsinki","Mecca"),input$date,"7","Asr")
  stopifnot(nrow(result)==29,all(result[,"Asr"]==794+1:29),
            all(result[,"Fajr"]==result[,"Asr"]+340-927))
  path <- output$month
  stopifnot(file.size(path)>1000)
})

for (endpoint in c("calendar","timings")) {
  period <- if (endpoint=="calendar") "2027/01" else "01-01-2027"
  url <- location_request(endpoint,period,"66.502, 25.728","7")$url
  stopifnot(endsWith(url,paste0(endpoint,"/",period,"?latitude=66.502&longitude=25.728&method=7")),
            grepl("ByAddress/",location_request(endpoint,period,"Oulu","7")$url))
}

testServer(server,{
  session$setInputs(ready="2027-01-01",date=as.Date("2027-01-01"),
    local=list(label="Rovaniemi, Lapland, Finland",query="66.5, 25.7"),
    reference=list(label="Mecca, Saudi Arabia",query="21.4, 39.8"),anchor="Dhuhr",method="7")
  stopifnot(home()$zone=="66.5, 25.7",away()$zone=="21.4, 39.8",
            grepl("Rovaniemi, Lapland, Finland",output$schedule$html,fixed=TRUE),
            file.size(output$month)>1000)
})

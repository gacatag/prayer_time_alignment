source("app.R")
fetch_day <- function(city,date,method) {
  minutes <- setNames(c(330,340,418,743,927,1069,1086,1130,1332,1463,1595),events)
  if (city=="Helsinki") minutes <- minutes + c(61,61,147,30,-133,-148,-123,-77,-50,0,49)
  list(minutes=minutes,zone=city)
}
stopifnot(identical(clock_text(c(-5,1445)),c("23:55 (-1d)","00:05 (+1d)")))
testServer(server,{
  session$setInputs(ready="2026-12-30",date=as.Date("2026-12-30"),local="Helsinki",
                    reference="Mecca",anchor="Dhuhr",method="7")
  stopifnot(grepl("06:10",output$schedule$html,fixed=TRUE))
  for (event in events[1:8]) {
    session$setInputs(anchor=event)
    x <- align_times(home()$minutes,away()$minutes,event)
    stopifnot(x[event]==home()$minutes[event],all(diff(x)==diff(away()$minutes)),
              grepl(paste0(event,"\n"),output$schedule$html,fixed=TRUE))
  }
})

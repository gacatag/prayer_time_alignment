events <- c("Imsak","Fajr","Sunrise","Dhuhr","Asr","Sunset","Maghrib","Isha","Firstthird","Midnight","Lastthird")
methods <- c("University of Tehran"=7, "Jafari · Ithna-Ansari"=0,
  "University of Islamic Sciences, Karachi"=1, "Islamic Society of North America"=2,
  "Muslim World League"=3, "Umm Al-Qura, Mecca"=4, "Egyptian General Authority of Survey"=5,
  "Gulf Region"=8, Kuwait=9, Qatar=10, Singapore=11, France=12, "Diyanet, Turkey"=13, Russia=14)

location_request <- function(endpoint, period, city, method) {
  parts <- trimws(strsplit(city,",",fixed=TRUE)[[1]])
  coords <- length(parts)==2 && all(grepl("^-?[0-9]+([.][0-9]+)?$",parts))
  path <- if (coords) endpoint else paste0(endpoint,"ByAddress")
  req <- httr2::request(paste0("https://api.aladhan.com/v1/",path,"/",period))
  if (coords) {
    stopifnot(all(abs(as.numeric(parts)) <= c(90,180)))
    req <- httr2::req_url_query(req,latitude=parts[1],longitude=parts[2])
  } else {
    req <- httr2::req_url_query(req,address=city)
  }
  httr2::req_url_query(req,method=as.character(method))
}

fetch_day <- function(city, date, method) {
  data <- location_request("timings",format(date,"%d-%m-%Y"),city,method) |>
    httr2::req_timeout(10) |> httr2::req_perform() |> httr2::resp_body_json()
  parse_day(data$data)
}

parse_day <- function(day) {
  times <- unlist(day$timings)[events]
  stopifnot(all(grepl("^[0-2][0-9]:[0-5][0-9]", times)))
  mins <- as.integer(substr(times,1,2))*60 + as.integer(substr(times,4,5))
  names(mins) <- events
  # The final three markers belong to the night following sunset.
  night <- events[9:11]
  mins[night] <- mins[night] + 1440*(mins[night] < mins["Sunset"])
  if (mins["Isha"] < mins["Sunset"]) mins["Isha"] <- mins["Isha"] + 1440
  if (mins["Imsak"] > mins["Fajr"]) mins["Imsak"] <- mins["Imsak"] - 1440
  list(minutes=mins, zone=day$meta$timezone)
}

align_times <- function(local, reference, anchor) {
  reference + (local[[anchor]] - reference[[anchor]])
}

clock_text <- function(x) {
  day <- x %/% 1440
  paste0(sprintf("%02d:%02d", (x %/% 60) %% 24, x %% 60),
         ifelse(day==0,"",sprintf(" (%+dd)", day)))
}
delta_text <- function(x) {
  ifelse(x==0,"0 min",paste0(ifelse(x>0,"+","−"),abs(x)," min"))
}

month_dates <- function(date) {
  start <- as.Date(format(date,"%Y-%m-01"))
  seq(start, seq(start,by="month",length.out=2)[2]-1, by="day")
}

fetch_month <- function(city, dates, method) {
  result <- location_request("calendar",format(dates[1],"%Y/%m"),city,method) |>
    httr2::req_timeout(25) |> httr2::req_perform() |> httr2::resp_body_json()
  days <- result$data
  keys <- vapply(days,function(d) d$date$gregorian$date,character(1))
  stopifnot(identical(unname(keys),format(dates,"%d-%m-%Y")))
  lapply(days,function(d) parse_day(d)$minutes)
}

monthly_times <- function(cities,date,method,anchor) {
  dates <- month_dates(date)
  local <- fetch_month(cities[1],dates,method)
  reference <- fetch_month(cities[2],dates,method)
  aligned <- Map(function(a,b) align_times(a,b,anchor),local,reference)
  do.call(rbind,aligned)
}

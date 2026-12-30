events <- c("Imsak","Fajr","Sunrise","Dhuhr","Asr","Sunset","Maghrib","Isha","Firstthird","Midnight","Lastthird")
methods <- c("University of Tehran"=7, "Jafari · Ithna-Ansari"=0,
  "University of Islamic Sciences, Karachi"=1, "Islamic Society of North America"=2,
  "Muslim World League"=3, "Umm Al-Qura, Mecca"=4, "Egyptian General Authority of Survey"=5,
  "Gulf Region"=8, Kuwait=9, Qatar=10, Singapore=11, France=12, "Diyanet, Turkey"=13, Russia=14)

fetch_day <- function(city, date, method) {
  url <- paste0("https://api.aladhan.com/v1/timingsByAddress/", format(date,"%d-%m-%Y"))
  data <- httr2::request(url) |>
    httr2::req_url_query(address=city, method=as.character(method)) |>
    httr2::req_timeout(10) |> httr2::req_perform() |> httr2::resp_body_json()
  times <- unlist(data$data$timings)[events]
  stopifnot(all(grepl("^[0-2][0-9]:[0-5][0-9]", times)))
  mins <- as.integer(substr(times,1,2))*60 + as.integer(substr(times,4,5))
  names(mins) <- events
  # The final three markers belong to the night following sunset.
  night <- events[9:11]
  mins[night] <- mins[night] + 1440*(mins[night] < mins["Sunset"])
  if (mins["Isha"] < mins["Sunset"]) mins["Isha"] <- mins["Isha"] + 1440
  if (mins["Imsak"] > mins["Fajr"]) mins["Imsak"] <- mins["Imsak"] - 1440
  list(minutes=mins, zone=data$data$meta$timezone)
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

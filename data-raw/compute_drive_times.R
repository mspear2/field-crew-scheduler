# Replace the estimated drive times with routed ones.
#
# NOT RUN during the build of this prototype: it needs the 'osrm' package and
# internet access to a routing server. Run it by hand from the project root
# whenever offices or sites change:
#
#   source("data-raw/compute_drive_times.R")
#
# By default this uses the public OSRM demo server, which is fine for a few
# thousand office-to-site pairs now and then but is not meant for heavy use.
# To use your own server: options(osrm.server = "https://your-server/")

library(osrm)
for (f in list.files("R", pattern = "[.]R$", full.names = TRUE)) if (!grepl("mod_", f)) source(f)

pool <- db_connect()
offices <- DBI::dbGetQuery(pool, "SELECT office_id, lon, lat FROM offices")
sites <- DBI::dbGetQuery(pool, "SELECT site_id, lon, lat FROM sites")

routed <- do.call(rbind, lapply(seq_len(nrow(offices)), function(i) {
  res <- osrmTable(src = offices[i, c("lon", "lat")], dst = sites[, c("lon", "lat")],
                   measure = c("duration", "distance"))
  Sys.sleep(1)  # be polite to the shared server
  data.frame(office_id = offices$office_id[i], site_id = sites$site_id,
             miles = round(as.numeric(res$distances) / 1609.344, 1),  # metres to miles
             minutes = round(as.numeric(res$durations)),              # already minutes
             method = "osrm")
}))
routed <- routed[stats::complete.cases(routed), ]

pool::poolWithTransaction(pool, function(conn) {
  for (i in seq_len(nrow(routed))) {
    DBI::dbExecute(conn, "DELETE FROM drive_times WHERE office_id = ? AND site_id = ?",
                   params = list(routed$office_id[i], routed$site_id[i]))
  }
  DBI::dbWriteTable(conn, "drive_times", routed, append = TRUE)
})
message(nrow(routed), " drive times updated.")
pool::poolClose(pool)

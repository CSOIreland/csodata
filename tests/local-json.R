library(csodata)

# A local import must never enter the download path, including on failure.
read_local <- cso_get_data
environment(read_local) <- list2env(
  list(cso_download_tbl = function(...) stop("unexpected download")),
  parent = environment(cso_get_data)
)

# Local JSON-stat paths retain their case, including directory names.
directory <- tempfile("MixedCase")
dir.create(directory)
fixture <- '{"version":"2.0","class":"dataset","id":["place"],"size":[2],"dimension":{"place":{"label":"Place","category":{"index":{"A":0,"B":1},"label":{"A":"First","B":"Second"}}}},"value":[11,22]}'
for (filename in c("Table.json", "Table.JSON")) {
  path <- file.path(directory, filename)
  writeLines(fixture, path)
  data <- read_local(path, pivot_format = "tall", use_factors = FALSE)
  stopifnot(identical(as.character(data$Place), c("First", "Second")),
            identical(as.numeric(data$value), c(11, 22)))
}

missing <- tryCatch(read_local(file.path(directory, "Missing.json")),
                    error = conditionMessage)
stopifnot(identical(missing, "Not a valid path to a .json file"))
unlink(directory, recursive = TRUE)

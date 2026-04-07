library(jsonlite)
library(mongolite)
library(fs)

mongo_url <- Sys.getenv("MONGO_URL", unset = "mongodb://localhost")
mongo_db  <- Sys.getenv("MONGO_DB", unset = "genomic_provenance")
mongo_col <- Sys.getenv("MONGO_COLLECTION", unset = "activity_logs")
json_dir  <- Sys.getenv("JSON_DIR", unset = "data/provenance_logs")

con <- mongo(collection = mongo_col, db = mongo_db, url = mongo_url)

files <- dir_ls(json_dir, regexp = "\\.json$", recurse = TRUE)
if (length(files) == 0) stop("No JSON files found in: ", json_dir)

docs <- lapply(files, function(f) {
  txt <- read_file(f)
  list(
    filename = path_file(f),
    json = txt,
    importedAt = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  )
})

con$drop()
res <- con$insert(docs)
print(res)
cat("Imported", length(files), "JSON-LD files into MongoDB collection", mongo_col, "\n")
library(jsonlite)
library(fs)

set.seed(7)
dir_create("data/provenance_logs")

nodes <- c("cresselia", "garchomp", "mewtwo", "lucario", "snorlax")
users <- c("salle_alumni", "anna.toedt", "lab_manager", "bioinfo01", "qc_operator")
cats  <- c("Genet", "RNASeq", "WGS", "Exome")
seqfu_versions <- c("1.22.3", "1.23.0", "1.24.1")
sha_versions <- c("sha256sum (GNU coreutils) 8.32", "sha256sum (GNU coreutils) 9.1")
nf_revisions <- c("24.10.4", "25.04.2", "25.10.0")

start <- as.POSIXct("2026-03-31 08:00:00", tz = "UTC")

for (i in 1:100) {
  sid <- sprintf("3D_%03d_S%d", 100 + i, sample(1:4, 1))
  st <- start + sample(0:(60 * 48), 1) * 60
  duration <- sample(90:1400, 1)
  et <- st + duration
  sha_ok <- runif(1) > 0.08
  seq_ok <- runif(1) > 0.12
  total_size <- sample(2000000000:18000000000, 1)

  obj <- list(
    "@context" = "http://www.w3.org/ns/prov#",
    "@id" = paste0("urn:uuid:", paste(sample(c(letters, 0:9), 32, TRUE), collapse = "")),
    "@type" = "Activity",
    label = paste("Processament complet de", sid),
    startTime = format(st, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    endTime = format(et, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    executionNode = sample(nodes, 1),
    sourceDirectory = "/data/input/",
    destinationDirectory = paste0("/data/output/", sid),
    wasAssociatedWith = list(
      list("@type" = "SoftwareAgent", label = "seqfu", version = sample(seqfu_versions, 1)),
      list("@type" = "SoftwareAgent", label = "sha256sum", version = sample(sha_versions, 1)),
      list("@type" = "SoftwareAgent", label = "Pipeline Nextflow fastq_prov", repository = "local", commitId = "N/A", revision = sample(nf_revisions, 1)),
      list(
        "@id" = paste0("urn:person:", sample(users, 1)),
        "@type" = "Person",
        label = paste("Usuari executor:", sample(users, 1)),
        actedOnBehalfOf = list("@id" = "https://ror.org/01y990p52", "@type" = "Organization", label = "La Salle")
      )
    ),
    generated = list(
      list("@type" = "Entity", label = "Verificació SHA256", description = "Resultat de la comprovació de checksum a destí", value = if (sha_ok) "OK" else "FAILED checksum mismatch"),
      list("@type" = "Entity", label = "Verificació Seqfu", description = "Resultat de la comprovació d'integritat del format FASTQ", value = if (seq_ok) "OK PE" else "ERROR malformed FASTQ"),
      list("@type" = "Entity", label = "FASTQ Files", totalSizeBytes = as.character(total_size), category = sample(cats, 1), fileCount = as.character(sample(c(2,2,2,4,6), 1)))
    )
  )

  write_json(obj, path("data/provenance_logs", paste0(sprintf("%03d", i), "_", sid, ".json")), pretty = TRUE, auto_unbox = TRUE)
}
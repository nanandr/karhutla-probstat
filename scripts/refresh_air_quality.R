argumen <- commandArgs(trailingOnly = TRUE)
if (length(argumen) != 2L) {
  stop("Worker AQI memerlukan tanggal mulai dan tanggal selesai.", call. = FALSE)
}

tanggal_mulai <- as.Date(argumen[[1]])
tanggal_selesai <- as.Date(argumen[[2]])
if (is.na(tanggal_mulai) || is.na(tanggal_selesai) ||
    tanggal_mulai > tanggal_selesai) {
  stop("Rentang tanggal worker AQI tidak valid.", call. = FALSE)
}

argumen_lengkap <- commandArgs(trailingOnly = FALSE)
file_script <- sub("^--file=", "", argumen_lengkap[grepl("^--file=", argumen_lengkap)][1])
if (length(file_script) == 0L || is.na(file_script) || !nzchar(file_script)) {
  stop("Lokasi worker AQI tidak dapat ditentukan.", call. = FALSE)
}

direktori_proyek <- normalizePath(
  file.path(dirname(file_script), ".."),
  winslash = "/",
  mustWork = TRUE
)
setwd(direktori_proyek)
source("R/data_source.R")

jalankan_worker <- function() {
  if (!dir.exists("data") && !dir.create("data", recursive = TRUE)) {
    stop("Direktori data tidak dapat dibuat.", call. = FALSE)
  }

  log_connection <- file("data/kualitas-udara-refresh.log", open = "at")
  on.exit({
    sink(type = "message")
    while (sink.number() > 0L) sink()
    if (isOpen(log_connection)) close(log_connection)
  }, add = TRUE)
  sink(log_connection, split = TRUE)
  sink(log_connection, type = "message")

  cat(sprintf(
    "[%s] Memulai pembaruan AQI Open-Meteo untuk %s sampai %s.\n",
    format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    tanggal_mulai,
    tanggal_selesai
  ))

  hasil <- tryCatch(
    perbarui_kualitas_udara_rentang(tanggal_mulai, tanggal_selesai),
    error = function(e) list(diperbarui = FALSE, alasan = conditionMessage(e))
  )

  status <- list(
    berhasil = isTRUE(hasil$diperbarui),
    waktu = Sys.time(),
    waktu_proses = Sys.time(),
    tanggal_mulai = tanggal_mulai,
    tanggal_selesai = tanggal_selesai,
    baris = hasil$baris,
    hasil_proses = hasil$alasan,
    pesan = if (isTRUE(hasil$diperbarui)) NULL else hasil$alasan
  )
  simpan_status_pembaruan_kualitas_udara(status)

  if (isTRUE(status$berhasil)) {
    message("Pembaruan AQI Open-Meteo berhasil.")
    0L
  } else if (identical(status$hasil_proses, "pembaruan sedang berjalan")) {
    message("Pembaruan AQI Open-Meteo lain sedang berjalan.")
    0L
  } else {
    message("Pembaruan AQI Open-Meteo gagal: ", status$pesan)
    1L
  }
}

if (jalankan_worker() != 0L) {
  quit(save = "no", status = 1L)
}

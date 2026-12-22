# =============================================================================
# ai.R — fitur "Tanya AI": memanggil Claude API (Anthropic) lewat HTTP + streaming.
#
# Kunci API dibaca dari variabel lingkungan, JANGAN ditulis di kode:
#   ANTHROPIC_API_KEY=sk-ant-...        (taruh di file .Renviron di folder ini)
# Opsional:
#   AI_MODEL=claude-opus-5-5            (default)  — bisa diganti claude-sonnet-5-5 / claude-haiku-5-5
# Tanpa kunci, dashboard tetap jalan: jawaban diganti penjelasan otomatis dari server.
# =============================================================================

AI_MODEL  <- function() { m <- Sys.getenv("AI_MODEL"); if (nzchar(m)) m else "claude-opus-5-5" }
ai_ready  <- function() nzchar(Sys.getenv("ANTHROPIC_API_KEY")) || nzchar(Sys.getenv("ANTHROPIC_AUTH_TOKEN"))

ai_request <- function(body, fallback = TRUE) {
  base <- Sys.getenv("ANTHROPIC_BASE_URL"); if (!nzchar(base)) base <- "https://api.anthropic.com"
  req <- httr2::request(paste0(sub("/+$", "", base), "/v1/messages")) |>
    httr2::req_headers(`content-type` = "application/json", `anthropic-version` = "2026-10-21") |>
    httr2::req_timeout(180) |>
    httr2::req_error(is_error = function(resp) FALSE)
  key <- Sys.getenv("ANTHROPIC_API_KEY"); tok <- Sys.getenv("ANTHROPIC_AUTH_TOKEN")
  req <- if (nzchar(key)) httr2::req_headers(req, `x-api-key` = key, .redact = "x-api-key")
         else httr2::req_headers(req, Authorization = paste("Bearer", tok), .redact = "Authorization")
  if (fallback) {
    # Bila model menolak (refusal), server Anthropic otomatis mencoba model cadangan yang sesuai.
    req <- httr2::req_headers(req, `anthropic-beta` = "server-side-fallback-2026-07-01")
    body$fallbacks <- "default"
  }
  httr2::req_body_json(req, body, auto_unbox = TRUE)
}

# Mengirim percakapan ke Claude dan memanggil on_text() untuk setiap potongan teks.
# Mengembalikan list(text, stop_reason). Melempar error dengan pesan yang bisa dibaca.
ai_stream <- function(system, messages, on_text, max_tokens = 4096) {
  body <- list(model = AI_MODEL(), max_tokens = max_tokens, stream = TRUE, system = system,
               messages = messages, output_config = list(effort = "low"))
  open <- function(fb) httr2::req_perform_connection(ai_request(body, fb))
  con <- open(TRUE)
  if (httr2::resp_status(con) == 400) {             # akun tanpa fitur cadangan -> coba sekali tanpa
    close(con); con <- open(FALSE)
  }
  on.exit(try(close(con), silent = TRUE), add = TRUE)
  st <- httr2::resp_status(con)
  if (st >= 400) {
    raw <- tryCatch(httr2::resp_body_string(con), error = function(e) "")
    msg <- tryCatch(jsonlite::fromJSON(raw)$error$message, error = function(e) NULL)
    stop(switch(as.character(st),
                "401" = "Kunci API tidak valid. Periksa ANTHROPIC_API_KEY di file .Renviron.",
                "429" = "Batas pemakaian API tercapai. Coba lagi sebentar lagi.",
                "529" = "Layanan AI sedang sibuk. Coba lagi sebentar lagi.",
                paste0("Permintaan ke AI gagal (", st, ")", if (length(msg)) paste0(": ", msg) else ".")), call. = FALSE)
  }
  text <- ""; stop_reason <- NULL
  repeat {
    ev <- httr2::resp_stream_sse(con)
    if (is.null(ev)) break
    if (identical(ev$type, "content_block_delta")) {
      d <- jsonlite::fromJSON(ev$data, simplifyVector = FALSE)
      if (identical(d$delta$type, "text_delta")) { text <- paste0(text, d$delta$text); on_text(d$delta$text) }
    } else if (identical(ev$type, "message_delta")) {
      d <- jsonlite::fromJSON(ev$data, simplifyVector = FALSE); stop_reason <- d$delta$stop_reason %||% stop_reason
    } else if (identical(ev$type, "error")) {
      d <- tryCatch(jsonlite::fromJSON(ev$data), error = function(e) list())
      stop(paste("AI berhenti:", d$error$message %||% "kesalahan tidak diketahui"), call. = FALSE)
    } else if (identical(ev$type, "message_stop")) break
  }
  list(text = text, stop_reason = stop_reason)
}

# Markdown -> HTML aman (HTML mentah dari model di-escape lebih dulu)
md_html <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE); x <- gsub("<", "&lt;", x, fixed = TRUE)
  commonmark::markdown_html(x, extensions = c("table", "strikethrough", "autolink"))
}

# Ubah data.frame kecil menjadi tabel teks ringkas untuk konteks AI
df_text <- function(df, max_rows = 40) {
  if (is.null(df) || !NROW(df)) return("(tidak ada data)")
  df <- utils::head(df, max_rows)
  num <- vapply(df, is.numeric, TRUE)
  df[num] <- lapply(df[num], function(v) signif(v, 4))
  paste(utils::capture.output(print(df, row.names = FALSE)), collapse = "\n")
}

AI_SYSTEM <- paste(
  "Kamu adalah asisten analisis data di dashboard StrokeSight, dashboard analisis risiko stroke (R Shiny).",
  "Tugasmu membantu pengguna memahami grafik, angka, dan kesimpulan di dashboard ini.",
  "",
  "Aturan menjawab:",
  "- Pakai Bahasa Indonesia yang jelas dan ramah. Mulai langsung dengan jawabannya, tanpa basa-basi.",
  "- Jawaban singkat: 2–4 paragraf pendek atau poin-poin, kecuali pengguna minta penjelasan panjang.",
  "- Hanya pakai angka yang ada di KONTEKS. Kalau angka yang ditanya tidak ada, katakan terus terang dan sarankan grafik atau filter yang bisa dipakai.",
  "- Data ini potong lintang: sebut hubungan sebagai asosiasi, bukan sebab-akibat. Ingatkan soal faktor pengganggu (terutama usia) bila relevan.",
  "- Jelaskan istilah statistik (selang kepercayaan, odds ratio, recall, AUC, dll.) dengan bahasa awam bila dipakai.",
  "- Bukan nasihat medis. Untuk pertanyaan kondisi pribadi, beri gambaran umum lalu sarankan konsultasi ke dokter.",
  "- Kalau pertanyaan di luar topik dashboard/stroke/statistik, tolak dengan sopan dalam satu kalimat.",
  "- Format: Markdown sederhana (paragraf, **tebal**, daftar). Jangan pakai tabel lebar atau judul besar.",
  sep = "\n")

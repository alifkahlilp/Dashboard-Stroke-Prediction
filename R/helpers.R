# =============================================================================
# helpers.R — format angka, statistik kecil, palet, tema plotly, komponen UI.
# Shiny memuat semua file di folder R/ secara otomatis sebelum app.R.
# =============================================================================

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

# ---- format angka gaya Indonesia --------------------------------------------
fmt <- function(x, d = 0) ifelse(is.finite(x), formatC(x, format = "f", digits = d, big.mark = ".", decimal.mark = ","), "–")
pct <- function(x, d = 1) ifelse(is.finite(x), paste0(fmt(100 * x, d), "%"), "–")
kali <- function(a, b, d = 1) if (is.finite(a) && is.finite(b) && b > 0) paste0(fmt(a / b, d), "×") else "–"
rate <- function(d) if (NROW(d)) mean(d$stroke) else NA_real_

# Selang kepercayaan Wilson 95% untuk proporsi
wilson <- function(k, n, z = 1.96) {
  if (!n) return(c(NA_real_, NA_real_))
  p <- k / n; den <- 1 + z^2 / n
  c0 <- (p + z^2 / (2 * n)) / den
  h <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / den
  c(max(0, c0 - h), min(1, c0 + h))
}

# Stroke rate per level sebuah kolom, lengkap dengan n, kasus, CI dan rata-rata usia
rates_by <- function(d, var, lev = NULL) {
  lev <- lev %||% sort(unique(as.character(d[[var]])))
  do.call(rbind, lapply(lev, function(l) {
    i <- as.character(d[[var]]) == l; s <- d$stroke[i]; n <- length(s); k <- sum(s); ci <- wilson(k, n)
    data.frame(l = l, n = n, k = k, r = if (n) k / n else NA_real_, lo = ci[1], hi = ci[2],
               age = if (n) mean(d$age[i]) else NA_real_, stringsAsFactors = FALSE)
  }))
}

cmp <- function(r, b) {
  if (!is.finite(r)) return("tidak dapat dibandingkan dengan")
  if (r > b * 1.2) "lebih tinggi dari" else if (r < b * .8) "lebih rendah dari" else "mirip dengan"
}
few <- function(d) {
  k <- sum(d$stroke)
  if (k < 10) sprintf('<span class="warn">Hanya %d kasus stroke pada filter ini, terlalu sedikit untuk disimpulkan.</span> ', k) else ""
}

# ---- palet: biru indigo = stroke, biru lavender muda = tidak stroke ------------
# Mengikuti referensi dashboard (DealDeck, Nexora, Finnova): satu biru indigo sebagai
# warna data utama, oranye hanya untuk arah negatif, merah dan kuning hanya untuk status.
# Tooltip memakai navy gelap dengan teks putih. Teks tidak memakai warna seri.
PAL <- list(
  light = list(paper = "#EEF0F6", surface = "#FFFFFF", ink = "#0F1222", ink2 = "#5B6075", grid = "#EEF0F5", axis = "#D9DCE6",
               stroke = "#4353F0", clear = "#B4BCF6", neg = "#F0883E", amber = "#F5A524", crit = "#E5484D", ref = "#8A8FA3",
               neutral = "#C9CDD9", soft = "#F1F2F7",
               seq = c("#F0F2FE", "#C9CFFB", "#8A96F6", "#4353F0", "#1D2582"), pop = "#13163A", popink = "#FFFFFF"),
  dark  = list(paper = "#0B0D1A", surface = "#151830", ink = "#ECEEF7", ink2 = "#A3A8C0", grid = "#22264A", axis = "#343963",
               stroke = "#8D98FF", clear = "#3A4282", neg = "#F7A266", amber = "#F7C04A", crit = "#FF7A7F", ref = "#8A8FA3",
               neutral = "#4A4F78", soft = "#1E2240",
               seq = c("#1A1E3C", "#27306E", "#3F4DC4", "#8D98FF", "#D6DAFF"), pop = "#F4F5FB", popink = "#0F1222")
)
FONT <- "Plus Jakarta Sans, Inter, system-ui, sans-serif"
seq_scale <- function(T) lapply(seq_along(T$seq), function(i) list((i - 1) / (length(T$seq) - 1), T$seq[i]))
alpha <- function(hex, a) { v <- grDevices::col2rgb(hex); sprintf("rgba(%d,%d,%d,%.2f)", v[1], v[2], v[3], a) }

# ---- tema plotly ---------------------------------------------------------------
ax <- function(T, ...) modifyList(list(gridcolor = T$grid, linecolor = T$axis, zeroline = FALSE, automargin = TRUE,
                                       tickfont = list(color = T$ink2), title = list(font = list(color = T$ink2, size = 12))), list(...))
lay <- function(p, T, x = list(), y = list(), legend = FALSE, margin = list(l = 56, r = 20, t = 8, b = 48), ...) {
  p |>
    layout(paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)", separators = ",.",
           font = list(family = FONT, color = T$ink2, size = 13), margin = margin,
           xaxis = do.call(ax, c(list(T), x)), yaxis = do.call(ax, c(list(T), y)), showlegend = legend,
           legend = list(orientation = "h", y = 1.1, x = 0, bgcolor = "rgba(0,0,0,0)", font = list(color = T$ink)),
           hoverlabel = list(bgcolor = T$pop, bordercolor = T$pop, font = list(family = FONT, color = T$popink %||% T$ink, size = 13)), ...) |>
    config(displayModeBar = FALSE, responsive = TRUE)
}
ref_line <- function(T, v, label = NULL, axis = "y") {
  sh <- if (axis == "y") list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = v, y1 = v, line = list(color = T$ref, dash = "dot", width = 1.5))
        else list(type = "line", yref = "paper", y0 = 0, y1 = 1, x0 = v, x1 = v, line = list(color = T$ref, dash = "dot", width = 1.5))
  an <- if (is.null(label)) list() else if (axis == "y")
    list(list(xref = "paper", x = 0.01, xanchor = "left", y = v, yanchor = "bottom", yshift = 2, showarrow = FALSE, text = label, font = list(color = T$ink2, size = 12)))
  else list(list(yref = "paper", y = 1, yanchor = "top", x = v, xanchor = "left", showarrow = FALSE, text = paste0(" ", label), font = list(color = T$ink2, size = 12)))
  list(shapes = list(sh), annotations = an)
}
ci_err <- function(a, T, horiz = FALSE) {
  e <- list(type = "data", symmetric = FALSE, array = 100 * (a$hi - a$r), arrayminus = 100 * (a$r - a$lo), color = T$ink2, thickness = 1.3, width = 4)
  e
}

# ---- komponen UI ---------------------------------------------------------------
ICON <- list(
  spark  = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M12 3l1.8 5.2L19 10l-5.2 1.8L12 17l-1.8-5.2L5 10l5.2-1.8z" fill="currentColor"/><path d="M19 15l.8 2.2L22 18l-2.2.8L19 21l-.8-2.2L16 18l2.2-.8z" fill="currentColor"/></svg>',
  filter = '<svg viewBox="0 0 24 24" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round"><path d="M4 6h16M7 12h10M10 18h4"/></svg>',
  moon   = '<svg class="moon" viewBox="0 0 24 24" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><path d="M21 12.8A9 9 0 1 1 11.2 3a7 7 0 0 0 9.8 9.8z"/></svg>',
  sun    = '<svg class="sun" viewBox="0 0 24 24" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round"><circle cx="12" cy="12" r="4"/><path d="M12 2v2M12 20v2M4.9 4.9l1.4 1.4M17.7 17.7l1.4 1.4M2 12h2M20 12h2M4.9 19.1l1.4-1.4M17.7 6.3l1.4-1.4"/></svg>',
  close  = '<svg viewBox="0 0 24 24" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round"><path d="M6 6l12 12M18 6L6 18"/></svg>',
  send   = '<svg viewBox="0 0 24 24" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><path d="M5 12h13M13 6l6 6-6 6"/></svg>',
  menu   = '<svg viewBox="0 0 24 24" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round"><path d="M4 7h16M4 12h16M4 17h16"/></svg>',
  home      = '<svg viewBox="0 0 24 24" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round"><path d="M3.5 10.5L12 4l8.5 6.5"/><path d="M5.5 9v10.5h13V9"/><path d="M10 19.5v-5h4v5"/></svg>',
  ringkasan = '<svg viewBox="0 0 24 24" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linejoin="round"><rect x="3.5" y="3.5" width="7" height="7" rx="2"/><rect x="13.5" y="3.5" width="7" height="7" rx="2"/><rect x="3.5" y="13.5" width="7" height="7" rx="2"/><rect x="13.5" y="13.5" width="7" height="7" rx="2"/></svg>',
  populasi  = '<svg viewBox="0 0 24 24" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round"><circle cx="9" cy="8" r="3.5"/><path d="M2.5 20c.6-3.6 3.2-5.5 6.5-5.5s5.9 1.9 6.5 5.5"/><path d="M16 4.8a3.3 3.3 0 0 1 0 6.4M18 14.8c2 .7 3.2 2.4 3.5 5.2"/></svg>',
  klinis    = '<svg viewBox="0 0 24 24" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round"><path d="M12 20s-7.5-4.4-7.5-10A4.3 4.3 0 0 1 12 7.2 4.3 4.3 0 0 1 19.5 10c0 5.6-7.5 10-7.5 10z"/><path d="M4 12.5h4l1.5-2.5 2.5 5 1.5-2.5H20"/></svg>',
  model     = '<svg viewBox="0 0 24 24" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round"><path d="M3.5 20.5h17"/><path d="M6.5 16.5v-5M11.5 16.5V6M16.5 16.5v-8"/></svg>',
  simulator = '<svg viewBox="0 0 24 24" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round"><path d="M4 6.5h9M17 6.5h3M4 17.5h3M11 17.5h9M4 12h5M13 12h7"/><circle cx="15" cy="6.5" r="2"/><circle cx="9" cy="17.5" r="2"/><circle cx="11" cy="12" r="2"/></svg>',
  data      = '<svg viewBox="0 0 24 24" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.8"><ellipse cx="12" cy="6" rx="7.5" ry="2.8"/><path d="M4.5 6v12c0 1.5 3.4 2.8 7.5 2.8s7.5-1.3 7.5-2.8V6M4.5 12c0 1.5 3.4 2.8 7.5 2.8s7.5-1.3 7.5-2.8"/></svg>',
  tim       = '<svg viewBox="0 0 24 24" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round"><circle cx="12" cy="12" r="8.5"/><path d="M12 11v5.5"/><circle cx="12" cy="7.8" r=".6" fill="currentColor"/></svg>',
  pulse     = '<svg viewBox="0 0 24 24" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.9" stroke-linecap="round" stroke-linejoin="round"><path d="M3 12h4l2.5-6 4 12 2.5-6H21"/></svg>',
  elder     = '<svg viewBox="0 0 24 24" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.9" stroke-linecap="round"><circle cx="12" cy="12" r="8.5"/><path d="M12 7v5l3.5 2"/></svg>',
  person    = '<svg viewBox="0 0 24 24" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.9" stroke-linecap="round"><circle cx="12" cy="8" r="3.8"/><path d="M4.5 20.5c.8-4 3.7-6 7.5-6s6.7 2 7.5 6"/></svg>',
  gauge     = '<svg viewBox="0 0 24 24" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.9" stroke-linecap="round"><path d="M4 17a8.5 8.5 0 1 1 16 0"/><path d="M12 14l4-4.5"/><circle cx="12" cy="14.5" r="1.2" fill="currentColor"/></svg>',
  heart     = '<svg viewBox="0 0 24 24" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.9" stroke-linejoin="round"><path d="M12 20s-7.5-4.4-7.5-10A4.3 4.3 0 0 1 12 7.2 4.3 4.3 0 0 1 19.5 10c0 5.6-7.5 10-7.5 10z"/></svg>',
  mark   = '<svg viewBox="0 0 32 32" aria-hidden="true"><circle cx="9" cy="9" r="3.2" fill="currentColor" opacity=".35"/><circle cx="16" cy="9" r="3.2" fill="currentColor" opacity=".35"/><circle cx="23" cy="9" r="3.2" fill="currentColor" opacity=".35"/><circle cx="9" cy="16" r="3.2" fill="currentColor" opacity=".35"/><circle cx="16" cy="16" r="3.2" fill="currentColor" opacity=".35"/><circle cx="23" cy="16" r="3.2" fill="var(--stroke)"/><circle cx="9" cy="23" r="3.2" fill="currentColor" opacity=".35"/><circle cx="16" cy="23" r="3.2" fill="currentColor" opacity=".35"/><circle cx="23" cy="23" r="3.2" fill="currentColor" opacity=".35"/></svg>'
)
ico <- function(n) HTML(ICON[[n]])

# Tombol segmen (pengganti radio). Nilainya dikirim ke Shiny lewat app.js.
seg <- function(id, label, choices, selected = choices[1]) {
  div(class = "field",
      tags$span(class = "flab", id = paste0(id, "-lab"), label),
      div(class = "seg", id = id, `data-value` = selected, role = "radiogroup", `aria-labelledby` = paste0(id, "-lab"),
          lapply(choices, function(ch) tags$button(type = "button", class = paste("seg-b", if (identical(ch, selected)) "on"), role = "radio",
                                                    `aria-checked` = tolower(identical(ch, selected)), `data-v` = ch, ch))))
}
pick <- function(id, label, choices, selected = choices[1]) {
  tags$label(class = "field", tags$span(class = "flab", label),
             tags$select(id = id, class = "pick", lapply(choices, function(o) tags$option(value = o, selected = if (identical(o, selected)) NA, o))))
}
rng <- function(id, label, value, min, max, step = 1, unit = "") {
  div(class = "field rng",
      tags$label(`for` = id, class = "flab", label, tags$b(class = "rv", `data-for` = id, value), unit),
      tags$input(id = id, class = "range", type = "range", value = value, min = min, max = max, step = step))
}
rng2 <- function(id, label, lo, hi) {
  div(class = "field rng2", id = id, `data-min` = lo, `data-max` = hi,
      tags$span(class = "flab", label, tags$b(class = "rv2", paste0(lo, "–", hi)), " tahun"),
      div(class = "dual",
          tags$input(type = "range", class = "range lo", min = lo, max = hi, value = lo, `aria-label` = paste(label, "minimum")),
          tags$input(type = "range", class = "range hi", min = lo, max = hi, value = hi, `aria-label` = paste(label, "maksimum"))))
}
ask_btn <- function(id, label = "Tanya AI", title = NULL) {
  tags$button(type = "button", class = "ask", `data-ask` = id, `aria-label` = paste(label, if (!is.null(title)) paste("tentang", title)), ico("spark"), tags$span(label))
}

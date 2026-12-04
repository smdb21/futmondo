# Precompute the fixed elevation once for reduced motion and unavailable canvas.
fm_stadium_elevation <- local({
  sectors <- vapply(0:7, function(i) sprintf(
    '<path fill="var(--fm-stand-%s,#f7f8fc)" d="M%.1f -88h38v59h-38z M%.1f -21h38v49h-38z"/>',
    if (i %% 2L) "stripe" else "base", 47.5+41*i, 47.5+41*i), character(1))
  rows <- c(-88+(0:27)*2.1, -21+(0:19)*2.45)
  paste0('<path fill="#b6c1bf" d="M46 -88h328V28H46z"/>', paste0(sectors, collapse=""),
    '<g fill="none" stroke="#273944" stroke-opacity=".38" stroke-dasharray=".4 1.6">',
    '<path stroke-width="59" d="M46 -58.5h328"/><path stroke-width="49" d="M46 3.5h328"/></g>',
    '<path fill="none" stroke="#283940" stroke-opacity=".46" stroke-width=".7" d="',
    paste0(sprintf("M46 %.2fh328", rows), collapse=" "), '"/>',
    '<path fill="#455860" d="M46 -29h328v6H46z"/>',
    '<path fill="#839397" d="M200 17h20v18h-20z"/><path fill="#243239" d="M200 14h20v14h-20z"/>',
    '<path fill="#b9c7c8" d="M198 12h24v4h-24z"/>',
    '<path fill="#8da3a8" d="M43 -99h334v11H43z"/><path fill="#415962" d="M43 -88h334v3H43z"/>',
    '<path stroke="#c5d1d0" stroke-width=".8" d="',
    paste0(sprintf("M%.1f -99l3 11", 46+(0:15)*20.5),collapse=" "), '"/>')
})

# Pitch and radar shared by the loader fallback and disconnect dialog.
fm_pitch_radar <- function(sweep = FALSE) {
  beam <- if (sweep) paste0(
    '<defs><clipPath id="fm-disconnect-pitch-clip">',
    '<rect x="38" y="36" width="344" height="208" rx="2"/></clipPath></defs>',
    '<g clip-path="url(#fm-disconnect-pitch-clip)"><g class="fm-radar-sweep" fill="currentColor">',
    '<path d="M210 140L109 -4A176 176 0 0 1 210 -36Z" opacity=".05"/>',
    '<path d="M210 140L144 -23A176 176 0 0 1 210 -36Z" opacity=".09"/>',
    '<path d="M210 140L177 -33A176 176 0 0 1 210 -36Z" opacity=".14"/>',
    '<path d="M210 140V-36" stroke="currentColor" stroke-width="1.6" opacity=".9"/>',
    '</g></g>'
  ) else '<path d="M210 140L286 64" stroke="currentColor" stroke-width="1.4" opacity=".5"/>'

  shiny::HTML(paste0(
      '<svg class="fm-loading-fallback" viewBox="-60 -108 540 360" focusable="false" aria-hidden="true">',
      fm_stadium_elevation,
      '<g fill="none" stroke="currentColor" stroke-width="1.4">',
      '<rect x="38" y="36" width="344" height="208" rx="2"/>',
      '<path d="M210 36V244 M38 91H87V189H38 M382 91H333V189H382 ',
      'M38 116H56V164H38 M382 116H364V164H382"/>',
      '<path d="M38 128h-7v24h7 M382 128h7v24h-7"/>',
      '<path opacity=".45" stroke-width=".8" d="M34.5 128v24 M385.5 128v24 ',
      'M31 134h7 M31 140h7 M31 146h7 M382 134h7 M382 140h7 M382 146h7"/>',
      '<circle cx="210" cy="140" r="36"/>',
      '<circle cx="210" cy="140" r="76" opacity=".2"/>',
      '<circle cx="210" cy="140" r="108" opacity=".12"/>',
      '</g>', beam, '<g fill="currentColor">',
      '<circle cx="82" cy="140" r="2.4"/><circle cx="138" cy="82" r="2.4"/>',
      '<circle cx="145" cy="188" r="2.4"/><circle cx="185" cy="109" r="2.4"/>',
      '<circle cx="248" cy="185" r="2.4"/><circle cx="282" cy="90" r="2.4"/>',
      '<circle cx="324" cy="143" r="2.4"/>',
      '</g></svg>'
  ))
}

# Decorative browser-only loading scene. See docs/progressive_loading.md.
fm_loading_visual <- function(id, compact = FALSE) {
  shiny::tags$div(
    id = id,
    class = paste("fm-loading-visual", if (isTRUE(compact)) "fm-loading-visual--compact"),
    `data-fm-loading` = "", `aria-hidden` = "true",
    fm_pitch_radar(),
    shiny::tags$canvas(class = "fm-loading-canvas", `aria-hidden` = "true")
  )
}

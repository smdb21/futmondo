# Precompute the fixed elevation once for reduced motion and unavailable canvas.
fm_stadium_elevation <- local({
  # A stroked concentric arc joins both straight runs tangentially.
  edge <- function(y) {
    r <- 52-y
    sprintf("M374 %.2fH46a%.2f %.2f 0 0 0 %.2f %.2fV238", y,r,r,-r,r)
  }
  stroke <- function(d, width, color) sprintf(
    '<path fill="none" stroke="%s" stroke-width="%s" d="%s"/>', color,width,d)
  sector <- function(i, y) {
    if (i < 5L) return(sprintf("M%.2f %.2fv-34.2", y-6,238-i*37.2-1.5))
    if (i >= 8L) return(sprintf("M%.2f %.2fh38", 47.5+(i-8)*41,y))
    r <- 52-y
    angles <- (i-5+c(.035,.965))*pi/6
    x <- 46-r*cos(angles)
    v <- 52-r*sin(angles)
    sprintf("M%.2f %.2fA%.2f %.2f 0 0 1 %.2f %.2f",x[1],v[1],r,r,x[2],v[2])
  }
  sectors <- vapply(0:15, function(i) paste0('<g fill="none" stroke="var(--fm-stand-',
    if (i %% 2L) "stripe" else "base", ',#f7f8fc)">',
    sprintf('<path stroke-width="59" d="%s"/><path stroke-width="49" d="%s"/>',
      sector(i,-58.5),sector(i,3.5)), '</g>'), character(1))
  rows <- c(-88+(0:27)*2.1,-21+(0:19)*2.45)
  paste0(stroke(edge(-30),116,"#b6c1bf"),paste0(sectors,collapse=""),
    '<g stroke-opacity=".38" stroke-dasharray=".4 1.6">',
    stroke(edge(-58.5),59,"#273944"),stroke(edge(3.5),49,"#273944"),'</g>',
    '<g stroke-opacity=".46">',stroke(paste(vapply(rows,edge,character(1)),collapse=" "),.7,"#283940"),'</g>',
    stroke(edge(-26),6,"#455860"),
    '<path fill="#839397" d="M200 17h20v18h-20z"/><path fill="#243239" d="M200 14h20v14h-20z"/>',
    '<path fill="#b9c7c8" d="M198 12h24v4h-24z"/>',
    stroke(edge(-93.5),11,"#8da3a8"),stroke(edge(-86.5),3,"#415962"),
    '<g stroke-dasharray=".8 19.7">',stroke(edge(-93.5),11,"#c5d1d0"),'</g>')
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
      '<svg class="fm-loading-fallback" viewBox="-150 -108 567 378" focusable="false" aria-hidden="true">',
      fm_stadium_elevation,
      '<g fill="#718187"><path d="M146 250h44v10h-44z M230 250h44v10h-44z"/></g>',
      '<g fill="none" stroke-width="4" stroke-dasharray="4 1">',
      '<path stroke="var(--fm-stand-base,#f7f8fc)" d="M148 255h40"/>',
      '<path stroke="var(--fm-away-seat,#2456a6)" d="M232 255h40"/></g>',
      '<path fill="#b3cbd0" fill-opacity=".35" stroke="#526c75" stroke-width="1"',
      ' d="M146 250h44v10h-44z M230 250h44v10h-44z"/>',
      '<g fill="none" stroke="#ffffff" stroke-width="1.4">',
      '<rect x="38" y="36" width="344" height="208" rx="2" fill="#517f58"/>',
      '<path d="M210 36V244 M38 91H87V189H38 M382 91H333V189H382 ',
      'M38 116H56V164H38 M382 116H364V164H382"/>',
      '<circle cx="210" cy="140" r="36"/>',
      '<g fill="#ffffff" stroke="none">',
      '<circle cx="74.04" cy="140" r="1.5"/><circle cx="345.96" cy="140" r="1.5"/></g></g>',
      '<g fill="none" stroke="currentColor" stroke-width="1.4">',
      '<g stroke-width=".65" opacity=".65">',
      '<path d="M38 128l-7 3.5 7 3.5-7 3.5 7 3.5-7 3.5 7 3.5-6 3',
      ' M31 128l7 3.5-7 3.5 7 3.5-7 3.5 7 3.5-7 3.5 6 3"/>',
      '<path transform="translate(420 0) scale(-1 1)" d="M38 128l-7 3.5 7 3.5-7 3.5 7 3.5-7 3.5 7 3.5-6 3',
      ' M31 128l7 3.5-7 3.5 7 3.5-7 3.5 7 3.5-7 3.5 6 3"/></g>',
      '<path d="M38 128q-3 .6-7 0v24q4-.6 7 0 M382 128q3 .6 7 0v24q-4-.6-7 0"/>',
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

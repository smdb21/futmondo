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
      '<svg class="fm-loading-fallback" viewBox="0 0 420 280" focusable="false" aria-hidden="true">',
      '<path fill="#aebbb9" d="M106 19h208v3h-208z M106 22h92v10h-92z M222 22h92v10h-92z"/>',
      '<g fill="none" stroke-width="3" stroke-dasharray="5 2">',
      '<path stroke="var(--fm-stand-base,#f7f8fc)" d="M108 29.5h88m28 0h88"/>',
      '<path stroke="var(--fm-stand-stripe,#f7f8fc)" d="M108 24.5h88m28 0h88"/></g>',
      '<path fill="#839397" d="M198 21h24v13h-24z"/><path fill="#243239" d="M198 25h24v5h-24z"/>',
      '<path fill="#bac5c3" d="M196 19h28v7h-28z"/>',
      '<path fill="#8da3a8" d="M104 5h212v14H104z"/><path fill="#536970" d="M104 18h212v2H104z"/>',
      '<path stroke="#b3c2c4" d="M120 5v13m24-13v13m24-13v13m24-13v13m24-13v13m24-13v13m24-13v13m24-13v13m24-13v13"/>',
      '<g fill="none" stroke="currentColor" stroke-width="1.4">',
      '<rect x="38" y="36" width="344" height="208" rx="2"/>',
      '<path d="M210 36V244 M38 91H87V189H38 M382 91H333V189H382 ',
      'M38 116H56V164H38 M382 116H364V164H382"/>',
      '<path d="M38 122H26V158H38 M382 122H394V158H382"/>',
      '<path opacity=".45" stroke-width=".8" d="M32 122V158 M388 122V158 ',
      'M26 131H38 M26 140H38 M26 149H38 M382 131H394 M382 140H394 M382 149H394"/>',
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

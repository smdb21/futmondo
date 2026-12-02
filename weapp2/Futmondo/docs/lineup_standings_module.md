# Lineup and standings · 2026-12-02

The single **Lineup & standings / Alineación y clasificación** destination uses the existing `classification` page ID. Its three tabs are **My team / Mi equipo**, **Rounds / Jornadas**, and **Overall / General**. The default is My team. The former `lineup` navigation target and saved Home shortcut resolve to this page without a preference migration or an extra restore write. The separate squad/market My team page remains unchanged.

## Selection and actions

My team starts with the current fixture group, then the latest published round by calendar chronology. Before any played round exists it opens Next round. While the calendar/history is loading it does not prematurely initialize an upcoming draft. The selector includes source-confirmed completed, running, partially played and published own-team history rounds, matched to opaque calendar IDs; future placeholders do not become historical lineups. Its horizontal round controls scroll on narrow screens.

Next round mounts the existing manual editor, historical-average Optimize, player options, captain/bench, coach preference and scheduled-save controls. A current round uses the existing live substitution controller and live preflights. Past rounds render the saved official formation and points without editing/substitution controls. Selected-round match cards use the same saved calendar and existing detail dialog. Drafting and submission still resolve the actual editable target independently of browsing.

Rounds retains its own round selection, standings, remaining-player counts, dream team and rewards. A team opens the existing formation dialog with independent round navigation; closing returns keyboard focus to that team's standings button. Overall uses official cumulative totals at the full range and retains the existing partial-range slider and bonus accounting. Selecting a different tab never changes the other tab's filters or draft. A context change resets the default subtab and own round selection and preserves existing account/league/scoring isolation; late reads cannot replace another context's values. Previously archived league periods retain their existing read-only results presentation, outside the active editor.

## Interfaces and resource ownership

- `lineup_standings_UI()` composes the three-tab shell with one editor instance and one standings instance. `lineup_browse_rounds(rounds, groups, history)` is a pure catalog/history projection returning keyed `{id, number}` references.
- `lineup_UI(..., browse_history=FALSE)` and `lineup_Server(..., browse_history=FALSE)` preserve standalone callers. The combined caller enables browsing. The server adds a `view()` reactive with `loading`, `upcoming`, `current`, `history` and `inactive` states. It reuses the current pitch controller and the shared historical pitch renderer.
- `classification_UI(..., view_input=NULL)` and `classification_Server(..., view=NULL)` optionally accept parent navigation while preserving existing standalone controls and their round/range behavior.

Only the visible subtab owns active reads. My team subscribes to the existing scoped own-team round history and displayed lineup; Rounds/Overall use their existing standings sources. My team's current/past views do not activate the editor's shared roster/transfer prerequisites. Successful API observations remain in existing database stores with their original source time, freshness, completeness and account/league/team/season/scoring context. This change creates no storage table, API route, dependency, worker job or polling loop. Memory remains a bounded accelerator, never the only durable record.

Current/past My team Refresh rereads saved observations and the existing worker publication state. Upcoming Refresh retains the existing lineup worker-page scope and draft-preserving publication callback. Rounds/Overall retain their round/range refresh scope. Opening/navigating the combined page adds no direct source acquisition; existing explicit match-detail and manual-action behavior remains as documented in the lineup module.

## Validation and operational limit

Focused fixture and browser checks cover current/past/upcoming selection, Optimize draft retention, disabled historical mutations, independent standings controls, rival dialogs, delayed reads and bilingual presentation. Existing scoring, substitution, editor and lifecycle checks are reused. See `data_review_results.md` for executed results and measured limits.

The owner reported a Supabase egress restriction on December 2: 12.82 GB used against 5.5 GB, with requests restricted until quota refill on December 6, 2026. This task uses offline fixtures, performs no production database validation, and does not claim the quota restriction or production data availability has been fixed. No billing, worker cadence or hosting configuration is changed.

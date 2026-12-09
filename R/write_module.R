# "Writing" mode, in five steps that feed each other: the journal template, the outline (the story of the paper), the page,
# the supplement and the check. The page itself is edited in the browser (www/write.js); this file builds the panes and the server.

wr_step_btn <- function(i, pane, lab, sub) tags$button(type = "button", class = "wr2-step wr-step", `data-pane` = pane, span(class = "n", i), span(class = "t", tags$b(lab), tags$small(id = paste0("wr_sub_", pane), sub)))

# a row of choices that behaves like the segmented controls of the other steps
wr_seg <- function(f, choices) div(class = "wr-segf", `data-f` = f, lapply(names(choices), function(n) tags$button(type = "button", `data-v` = unname(choices[[n]]), n)))
wr_row <- function(lab, ...) div(class = "wr-frow", span(class = "wr-flab", lab), div(class = "wr-fval", ...))
wr_num_in <- function(f, step = 1, min = 0, w = "90px", suffix = NULL) tagList(tags$input(type = "number", `data-f` = f, step = step, min = min, style = paste0("width:", w)), if (!is.null(suffix)) span(class = "wr-fsuf", suffix))
wr_chk <- function(f, lab) tags$label(class = "wr-fchk", tags$input(type = "checkbox", `data-f` = f), span(lab))

wr_fmt_ui <- function() {
  # every rule on one line, with what is in use; "Change" opens only that rule, with an example of the result beside it
  rrow <- function(id, name, ..., ex = NULL) div(class = "wr2-rrow", `data-rule` = id,
    div(class = "h", onclick = sprintf("wrRule('%s')", id), span(class = "n", name), span(class = "v", tags$b(class = "vb", ""), span(class = "vs", "")), tags$button(type = "button", class = "x", span(class = "o", "Change"), span(class = "c", "Close"))),
    div(class = "ed", div(class = "f", ...), if (!is.null(ex)) div(class = "ex", span(class = "wr2-cap", "How it will read"), ex),
      div(class = "done", tags$button(type = "button", class = "wr2-pill", onclick = sprintf("wrRuleReset('%s')", id), "Back to the journal's rule"), tags$button(type = "button", class = "wr2-pill pri", onclick = "wrRule(null)", "Done"))))
  div(class = "wr-fmtbox wr2-rulelist",
    rrow("page", "Page",
            wr_row("Font", tags$select(`data-f` = "font", lapply(WR_FONTS, function(x) tags$option(value = x, x)))),
            wr_row("Size", wr_num_in("size", 0.5, 8, suffix = "pt")),
            wr_row("Paper", wr_seg("paper", c("Letter" = "letter", "A4" = "a4"))),
            wr_row("Line spacing", wr_seg("lh", c("Single" = "1", "1.5" = "1.5", "Double" = "2"))),
            wr_row("Margins", wr_seg("margin", c("2 cm" = "0.8", "2.54 cm" = "1", "3 cm" = "1.2"))),
            wr_row("Alignment", wr_seg("align", c("Left" = "left", "Justified" = "justify"))),
            wr_row("First-line indent", wr_seg("indent", c("None" = "0", "0.5 cm" = "0.2", "1.27 cm" = "0.5"))),
            wr_row("Space after paragraphs", wr_seg("pspace", c("None" = "0", "6 pt" = "6", "12 pt" = "12"))),
            wr_row("Also", wr_chk("lines", "Line numbers"), wr_chk("pages", "Page numbers"))),
    rrow("ref", "References",
            wr_row("Style", wr_seg("ref", c("Vancouver" = "vancouver", "AMA" = "ama", "APA" = "apa", "Harvard" = "harvard", "Chicago" = "chicago", "IEEE" = "ieee", "Nature" = "nature", "ABNT" = "abnt"))),
            wr_row("Citation in the text", wr_seg("cite", c("[1]" = "brackets", "(1)" = "paren", "Superscript¹" = "super", "(Author, year)" = "authoryear"))),
            wr_row("Order of the list", wr_seg("ref_order", c("As cited in the text" = "cite", "Alphabetical" = "alpha"))),
            wr_row("Authors before et al.", wr_seg("etal", c("3" = "3", "6" = "6", "All" = "99"))),
            wr_row("Also", wr_chk("doi", "Add the DOI")), ex = div(id = "wr_ref_prev", class = "wr2-expp", "Cite a reference in the text to see it here.")),
    rrow("abs", "Abstract",
            wr_row("Abstract", wr_seg("abs", c("Structured" = "structured", "One paragraph" = "unstructured"))),
            wr_row("Headings", tags$input(type = "text", `data-f` = "abs_heads", style = "width:100%", placeholder = "Background; Methods; Results; Conclusions"), span(class = "wr-fsuf", "separated by ;")),
            wr_row("Also", wr_chk("keypoints", "Key points before the abstract"))),
    rrow("num", "Numbers",
            wr_row("Decimal places", wr_seg("dec", c("1" = "1", "2" = "2", "3" = "3")), span(class = "wr-fsuf", "for ratios and their CI")),
            wr_row("Confidence interval", wr_seg("ci", c("0.78 to 1.20" = "to", "0.78–1.20" = "dash", "0.78, 1.20" = "comma", "[0.78; 1.20]" = "bracket"))),
            wr_row("P values", wr_seg("pstyle", c("p = 0.03" = "p = 0.03", "P = .03" = "P = .03", "P = 0.030" = "P = 0.030"))),
            wr_row("Leading zero", wr_seg("lead0", c("0.97" = "true", ".97" = "false"))),
            wr_row("Thousands", wr_seg("thou", c("1,736" = ",", "1736" = "none", "1 736" = "space"))),
            wr_row("Heterogeneity", wr_seg("het", c("I² and τ²" = "i2tau", "I² only" = "i2", "With Q and its p" = "q"))), ex = tagList(div(class = "wr2-expp", id = "wr_fmt_prev", p(id = "wr_fmt_prev_t", "")), tags$small(class = "wr2-exnote", "The numbers in this example are made up, to show the style."))),
    rrow("head", "Headings",
            wr_row("Level 1 (Methods)", wr_seg("h1", c("Bold" = "bold", "Bold capitals" = "bold-caps", "Capitals" = "caps"))),
            wr_row("Level 2", wr_seg("h2", c("Bold" = "bold", "Bold italic" = "bold-italic", "Italic" = "italic"))),
            wr_row("Level 3", wr_seg("h3", c("Italic" = "italic", "Bold" = "bold", "Plain" = "plain"))),
            wr_row("Numbering", wr_chk("numbered", "Number the headings (1. Introduction, 2. Methods)")),
            wr_row("Names", div(class = "wr-ttls",
              lapply(names(c(intro = 1, methods = 1, results = 1, discussion = 1, conclusions = 1)), function(k) tags$label(span(c(intro = "Introduction", methods = "Methods", results = "Results", discussion = "Discussion", conclusions = "Conclusions")[[k]]), tags$input(type = "text", `data-ttl` = k)))))),
    rrow("fig", "Figures and tables",
            wr_row("Figures and tables", wr_seg("figs", c("At the end" = "end", "In the text" = "inline"))),
            wr_row("Legends", wr_seg("legends", c("Under each figure" = "under", "On a separate page" = "page")))),
    rrow("tp", "Title page",
            wr_row("On the title page", wr_chk("tp_authors", "Authors"), wr_chk("tp_affil", "Affiliations"), wr_chk("tp_orcid", "ORCID"), wr_chk("tp_corr", "Corresponding author"), wr_chk("tp_running", "Running title"), wr_chk("tp_kw", "Keywords"), wr_chk("tp_counts", "Word counts")),
            wr_row("Keywords, at most", wr_num_in("kw", 1, 0))),
    rrow("lim", "Limits and sections",
            wr_row("Count", wr_seg("count", c("Words" = "words", "Characters" = "chars", "Characters with spaces" = "chars_sp"))),
            wr_row("Abstract, at most", wr_num_in("abs_words", 10, 0)), wr_row("Main text, at most", wr_num_in("main_words", 100, 0)),
            wr_row("Figures, at most", wr_num_in("max_figs", 1, 0, suffix = "0 = no limit")), wr_row("Tables, at most", wr_num_in("max_tabs", 1, 0, suffix = "0 = no limit")),
            wr_row("References, at most", wr_num_in("max_refs", 5, 0, suffix = "0 = no limit")),
            wr_row("Sections", div(class = "wr-secs", lapply(WR_SECTIONS, function(s) tags$label(class = "wr-fchk", tags$input(type = "checkbox", `data-sec` = s$id), span(s$title)))))))
}

# the same head on every card of the pages of Writing (not Write): number, title, what it is for, its button
wr_card_head <- function(k, title, help, act = NULL) div(class = "wr2-ch", span(class = "k", k), div(class = "tt", tags$h3(title), p(help)), if (!is.null(act)) div(class = "act", act))
wr_intro <- function(title, line, toc = NULL) div(class = "wr2-intro", div(tags$h2(title), p(line)),
  if (length(toc)) div(class = "wr2-toc", lapply(names(toc), function(n) tags$a(href = "#", onclick = sprintf("wrToCard('%s');return false;", toc[[n]]), n))))
wr_endnav <- function(prev = NULL, nxt = NULL) div(class = "wr2-endnav",
  if (!is.null(prev)) tags$button(type = "button", class = "wr2-pill", onclick = sprintf("wrGo('%s')", prev[1]), HTML(paste("&larr;", prev[2]))) else span(),
  if (!is.null(nxt)) tags$button(type = "button", class = "wr2-pill pri", onclick = sprintf("wrGo('%s')", nxt[1]), HTML(paste(nxt[2], "&rarr;"))))

wr_outline_wrap <- function() div(class = "wr-pane", `data-pane` = "outline",
  wr_intro("What the paper says", "The story first, then who writes each part. Everything here shapes the drafts in Write.",
    c("1 Message" = "wr_c_p1", "2 Outcomes" = "wr_c_p2", "3 Also reported" = "wr_c_p3", "4 At a glance" = "wr_c_p4", "5 Only you" = "wr_c_p5")),
  uiOutput("wr_outline_ui"),
  wr_endnav(c("journal", "Journal"), c("write", "Next: Write")))

wr_supp_wrap <- function() {
  div(class = "wr-pane", `data-pane` = "supp",
    wr_intro("Figures, tables and supplement", "What goes in the paper and what goes in the supplement. Everything is drawn from your project.", c("1 In the paper" = "wr_c_s1", "2 Supplement" = "wr_c_s2")),
    div(class = "wr2-card wr2-figsmain", id = "wr_c_s1",
      wr_card_head(1, "In the paper", "Each one is drawn from your project and changes when the analysis changes. It goes at the end of the paper or into the text, as the journal asks.", span(id = "wr_figlim", class = "wr2-figlim", "")),
      div(id = "wr_figs_main")),
    div(class = "wr2-card wr2-suppcard", id = "wr_c_s2",
    wr_card_head(2, "Supplement", "What reviewers usually ask for: the search strategies, the PRISMA checklist, the excluded studies with the reason, the risk of bias of each study."),
    div(class = "wr2-cols wr2-supp",
      div(class = "wr2-colside",
        div(class = "wr2-add", tags$button(type = "button", onclick = "wrSuppAdd('image')", span("▣"), "Image"), tags$button(type = "button", onclick = "wrSuppAdd('table')", span("▦"), "Table"),
          tags$button(type = "button", onclick = "wrSuppAdd('text')", span("¶"), "Text"), tags$button(type = "button", onclick = "wrSuppAdd('file')", span("⎘"), "File")),
        uiOutput("wr_supp_pick")),
      div(class = "wr2-colmain", uiOutput("wr_supp_edit"),
        div(class = "wr2-card wr2-sprev", uiOutput("wr_supp_ui"),
          div(class = "wr2-dl", span("Download"), tags$button(type = "button", class = "wr2-pill", onclick = "wrExport('supp')", ".docx"), tags$button(type = "button", class = "wr2-pill", onclick = "wrPrint('supp')", "Print or save as PDF"),
            downloadButton("wr_dl_files", "Your files (.zip)", class = "wr2-pill"))))),
    ), wr_endnav(c("write", "Write"), c("check", "Next: Check and download")),
    tags$input(type = "file", id = "wr_supp_file", style = "display:none"))
}

wr_journal_wrap <- function() {
  div(class = "wr-pane", `data-pane` = "journal",
    wr_intro("The journal and its rules", "Choose the journal first: its rules shape the page, the numbers and the references while you write.", c("1 Journal" = "wr_c_j1", "2 Rules" = "wr_c_j2", "3 Limits" = "wr_c_j3")),
    div(class = "wr2-card wr2-jcard", id = "wr_c_j1", wr_card_head(1, "Choose the journal", "Its rules fill in everything below. Journals change their rules, so check them against the Instructions for Authors."), uiOutput("wr_tpls")),
    div(class = "wr2-card", id = "wr_c_j2", wr_card_head(2, "The rules", "Each line is one rule. Click Change to edit it; the page on the right shows how your paper will look."),
      div(class = "wr2-rulesgrid", wr_fmt_ui(),
        div(class = "wr2-sample", div(class = "wr2-samplehd", span(class = "wr2-cap", "How your paper will look"), tags$button(type = "button", class = "wr2-pill sm", onclick = "wrSampleBig()", span(class = "o", "See it full size"), span(class = "c", "Close"))),
          div(id = "wr_sample", class = "wr2-samplepage", onclick = "wrSampleBig()", title = "Click to see the page at full size"),
          tags$small(class = "wr2-exnote", "The text and the numbers of this page are an example; the font, spacing, headings, numbers and references follow your rules.")))),
    div(class = "wr2-card wr2-jlim", id = "wr_c_j3", wr_card_head(3, "The limits of the journal", "They follow you in Write and in the check.", tags$button(type = "button", class = "wr2-pill sm", onclick = "wrLayout('lim')", "Change")), div(id = "wr_limits2", class = "wr2-fits")),
    wr_endnav(NULL, c("outline", "Next: Plan")))
}

wr_check_wrap <- function() {
  dl <- function(js, ico, t, sub) tags$button(type = "button", class = "wr2-exp", onclick = js, span(class = "ico", ico), span(tags$b(t), tags$small(sub)))
  div(class = "wr-pane", `data-pane` = "check",
    wr_intro("Check and download", "The last look before you submit, then the files in the format of the journal."),
    div(class = "wr2-card wr2-chkcard", id = "wr_c_c1",
      wr_card_head(1, "Check before you submit", "Numbers that do not match the project, PRISMA items missing, figures and tables not cited, the limits of the journal.",
        div(class = "wr2-chkbtns", uiOutput("wr_ai_btn", inline = TRUE), tags$button(type = "button", class = "wr2-pill pri", onclick = "wrCheck(false)", "Check now"))),
      p(class = "wr2-h wr2-when", tags$b(id = "wr_chk_when", "Not checked yet")),
      uiOutput("wr_findings")),
    div(class = "wr2-card wr2-res", id = "wr_c_c2", wr_card_head(2, "Download", "In the format of the journal chosen in step 1."),
      div(class = "wr2-dls", dl("wrExport('main')", "M", "Manuscript", ".docx · your template, figures and tables"), dl("wrExport('supp')", "S", "Supplement", ".docx · every item, your images inside"), dl("wrPrint('main')", "P", "PDF", "Opens the print window"))),
    wr_endnav(c("supp", "Figures and supplement"), NULL),
    div(style = "display:none", downloadButton("wr_dl_main", "m"), downloadButton("wr_dl_supp", "s")))
}

# the icons of the toolbar of Write (drawn on a 24 grid, 2px line, like the rest of the app)
WR_ICONS <- list(
  undo = '<path d="M9 14 4 9l5-5"/><path d="M4 9h10.5a5.5 5.5 0 0 1 0 11H11"/>',
  redo = '<path d="m15 14 5-5-5-5"/><path d="M20 9H9.5a5.5 5.5 0 0 0 0 11H13"/>',
  bold = '<path d="M6 12h9a4 4 0 0 1 0 8H7a1 1 0 0 1-1-1V5a1 1 0 0 1 1-1h7a4 4 0 0 1 0 8"/>',
  italic = '<line x1="19" x2="10" y1="4" y2="4"/><line x1="14" x2="5" y1="20" y2="20"/><line x1="15" x2="9" y1="4" y2="20"/>',
  underline = '<path d="M6 4v6a6 6 0 0 0 12 0V4"/><line x1="4" x2="20" y1="20" y2="20"/>',
  sup = '<path d="m4 19 8-8"/><path d="m12 19-8-8"/><path d="M20 12h-4c0-1.5.44-2 1.5-2.5S20 8.33 20 7c0-.47-.17-.93-.48-1.29a2.1 2.1 0 0 0-2.62-.44c-.42.24-.74.61-.9 1.06"/>',
  sub = '<path d="m4 5 8 8"/><path d="m12 5-8 8"/><path d="M20 19h-4c0-1.5.44-2 1.5-2.5S20 15.33 20 14c0-.47-.17-.93-.48-1.29a2.1 2.1 0 0 0-2.62-.44c-.42.24-.74.62-.9 1.07"/>',
  text = '<path d="M13 4v16"/><path d="M17 4v16"/><path d="M19 4H9.5a4.5 4.5 0 0 0 0 9H13"/>',
  heading = '<path d="M6 12h12"/><path d="M6 20V4"/><path d="M18 20V4"/>',
  list = '<path d="M3 12h.01"/><path d="M3 18h.01"/><path d="M3 6h.01"/><path d="M8 12h13"/><path d="M8 18h13"/><path d="M8 6h13"/>',
  olist = '<path d="M10 12h11"/><path d="M10 18h11"/><path d="M10 6h11"/><path d="M4 10h2"/><path d="M4 6h1v4"/><path d="M6 18H4c0-1 2-2 2-3s-1-1.5-2-1"/>',
  quote = '<path d="M16 3a2 2 0 0 0-2 2v6a2 2 0 0 0 2 2 1 1 0 0 1 1 1v1a2 2 0 0 1-2 2 1 1 0 0 0-1 1v2a1 1 0 0 0 1 1 6 6 0 0 0 6-6V5a2 2 0 0 0-2-2z"/><path d="M5 3a2 2 0 0 0-2 2v6a2 2 0 0 0 2 2 1 1 0 0 1 1 1v1a2 2 0 0 1-2 2 1 1 0 0 0-1 1v2a1 1 0 0 0 1 1 6 6 0 0 0 6-6V5a2 2 0 0 0-2-2z"/>',
  image = '<rect width="18" height="18" x="3" y="3" rx="2"/><circle cx="9" cy="9" r="2"/><path d="m21 15-3.09-3.09a2 2 0 0 0-2.82 0L6 21"/>',
  clear = '<path d="M4 7V4h16v3"/><path d="M5 20h6"/><path d="M13 4 8 20"/><path d="m15 15 5 5"/><path d="m20 15-5 5"/>',
  minus = '<path d="M5 12h14"/>', plus = '<path d="M5 12h14"/><path d="M12 5v14"/>')
wr_ico <- function(k) HTML(sprintf('<svg width="18" height="18" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true">%s</svg>', WR_ICONS[[k]]))

write_ui <- function() {
  div(class = "review wr wr2",
    div(class = "wr2-top",
      div(class = "wr2-bar",
        wr_step_btn(1, "journal", "Journal", ""), wr_step_btn(2, "outline", "Plan", "What the paper says"), wr_step_btn(3, "write", "Write", "Section by section"),
        wr_step_btn(4, "supp", "Figures and supplement", ""), wr_step_btn(5, "check", "Check and download", "Not checked"),
        span(id = "wr_saved", class = "wr-saved", style = "display:none")),
      div(class = "wr2-strip wr2-wstrip", id = "wr_wstrip", span(class = "sp", "✦"), span(id = "wr_wstrip_t", ""), tags$button(type = "button", class = "wr2-pill", onclick = "wrClear()", "Start the page again"), tags$button(type = "button", class = "wr2-pill", onclick = "wrBuild()", "Draft what is missing"))),
    div(class = "wr2-body",
      wr_journal_wrap(),
      wr_outline_wrap(),
      div(class = "wr-pane", `data-pane` = "write",
        div(class = "wr2-ws",
          div(class = "wr2-card wr2-paper", div(class = "wr2-cap", "Paper"), div(id = "wr_paper"), div(class = "wr2-cap wr2-cap2", "Limits"), div(id = "wr_limits")),
          div(class = "wr2-pagecol",
            div(class = "wr-bar wr2-tool", id = "wr_toolbar",
              # one set of drawn icons, same size and line, one row; the name of each is in its tooltip
              lapply(list(list("undo", wr_ico("undo"), "Undo (Ctrl or Cmd + Z)"), list("redo", wr_ico("redo"), "Redo"), list("|"),
                list("bold", wr_ico("bold"), "Bold"), list("italic", wr_ico("italic"), "Italic"), list("underline", wr_ico("underline"), "Underline"),
                list("superscript", wr_ico("sup"), "Superscript"), list("subscript", wr_ico("sub"), "Subscript"), list("|"),
                list("p", wr_ico("text"), "Normal text"), list("h3", wr_ico("heading"), "Subheading"), list("insertUnorderedList", wr_ico("list"), "Bulleted list"), list("insertOrderedList", wr_ico("olist"), "Numbered list"), list("|"),
                list("removeFormat", wr_ico("clear"), "Clear formatting")),
                function(b) if (identical(b[[1]], "|")) span(class = "wr-sep") else tags$button(type = "button", class = "wr-tb", title = b[[3]], `aria-label` = b[[3]], `data-cmd` = b[[1]], b[[2]])),
              # the two actions of Ponderis itself, with their names
              span(class = "wr2-tfill"),
              tags$button(type = "button", class = "wr-tb wr2-ins", title = "Cite a reference (a study of the review or one you add)", `data-cmd` = "ref", wr_ico("quote"), span("Cite")),
              tags$button(type = "button", class = "wr-tb wr2-ins", title = "Cite a figure, table or supplement item", `data-cmd` = "cite", wr_ico("image"), span("Figure")),
              div(id = "wr_citemenu", class = "wr-citemenu")),
            div(id = "wr_banner", class = "wr-banner", style = "display:none"),
            div(class = "wr2-desk", div(id = "wr_page", class = "wr-page", contenteditable = "true", spellcheck = "true"),
              # the size of the page on the screen, in the corner of the page; the paper itself does not change
              div(class = "wr2-zoom", tags$button(type = "button", class = "wr-tb", title = "Smaller", `aria-label` = "Smaller", onclick = "wrZoom(-1)", wr_ico("minus")),
                tags$button(type = "button", class = "wr-tb zl", id = "wr_zoomlbl", title = "Fit the page to the column", onclick = "wrZoom(0)", "Fit"),
                tags$button(type = "button", class = "wr-tb", title = "Larger", `aria-label` = "Larger", onclick = "wrZoom(1)", wr_ico("plus"))))),
          div(class = "wr2-card wr2-panel",
            div(class = "wr-tabs wr2-tabs3", tags$button(type = "button", class = "on", `data-st` = "plan", "Guide"), tags$button(type = "button", `data-st` = "fig", title = "Figures and tables", "Figures"), tags$button(type = "button", `data-st` = "ref", title = "References", "References"), tags$button(type = "button", `data-st` = "auth", "Authors")),
            div(id = "wr_side_body", class = "wr-side-body"),
            div(id = "wr_auth_host", class = "wr-side-body", style = "display:none", uiOutput("wr_authors_ui"))))),
      wr_supp_wrap(),
      wr_check_wrap()))
}

# the manuscript counts as written when each main section has text of its own (placeholders and empty drafts do not count);
# opening Writing alone saves a page, so "something saved" is not enough
wr_words_by_sec <- function(wr) {
  st <- tryCatch(jsonlite::fromJSON(wr %||% "", simplifyVector = FALSE), error = function(e) NULL); doc <- st$doc %||% ""
  if (!nzchar(doc)) return(integer())
  parts <- strsplit(doc, '<section[^>]*data-sec="', perl = TRUE)[[1]][-1]
  out <- integer()
  for (x in parts) { id <- sub('".*$', "", substr(x, 1, 40)); t <- gsub('<span class="wr-ph"[^>]*>[^<]*</span>', " ", sub("^[^>]*>", "", x), perl = TRUE)
    t <- gsub('<div class="wr-(lbtag|gone)".*?</div>', " ", t, perl = TRUE); t <- gsub("<h2[^>]*>.*?</h2>", " ", t, perl = TRUE); t <- gsub("<[^>]+>", " ", t); t <- gsub("&[a-z#0-9]+;", " ", t)
    out[[id]] <- length(regmatches(t, gregexpr("[[:alnum:]][[:alnum:]'.,%-]*", t))[[1]]) }
  out
}
wr_done <- function(wr) { w <- wr_words_by_sec(wr); main <- c("intro", "methods", "results", "discussion", "conclusions"); all(main %in% names(w)) && all(w[main] >= 20) }

# ------------------------------------------------------------------------------------------------------------------ numbers to insert
# the numbers of the project, ready to drop into the text where the cursor is (the Guide panel of Write). Only what the project holds.
wr_chips <- function(F) {
  out <- list(); add <- function(sec, label, text) for (s in sec) out[[length(out) + 1]] <<- list(sec = s, label = label, text = text)
  cn <- F$cn; n <- function(x) suppressWarnings(as.integer(x %||% NA)); plur <- function(k, one, many) if (isTRUE(k == 1)) one else many
  if (!is.null(cn)) {
    if (isTRUE(n(cn$identified) > 0)) add("results", "Records found", sprintf("%s %s", wr_n(cn$identified), plur(n(cn$identified), "record", "records")))
    if (isTRUE(n(cn$removed) > 0)) add("results", "Duplicates removed", sprintf("%s %s removed", wr_n(cn$removed), plur(n(cn$removed), "duplicate", "duplicates")))
    if (isTRUE(n(cn$screened) > 0)) add("results", "Screened", sprintf("%s titles and abstracts screened", wr_n(cn$screened)))
    if (isTRUE(n(cn$read) > 0)) add("results", "Full texts read", sprintf("%s full-text %s assessed", wr_n(cn$read), plur(n(cn$read), "report", "reports")))
    inc <- n(tryCatch(cn$ft[["include"]], error = function(e) NA)); if (isTRUE(inc > 0)) add(c("results", "discussion"), "Studies included", sprintf("%s %s included", wr_n(inc), plur(inc, "study", "studies")))
    if (isTRUE(n(cn$ma_n) > 0)) add(c("results", "discussion"), "In the meta-analysis", sprintf("%s %s in the meta-analysis", wr_n(cn$ma_n), plur(n(cn$ma_n), "study", "studies")))
  }
  src <- F$sources; if (!is.null(src) && NROW(src) && "name" %in% names(src)) { nm <- as.character(src$name[nzchar(src$name)]); if (length(nm)) add("methods", "Databases", paste(nm, collapse = ", ")) }
  if (isTRUE(F$n_rev >= 2)) add("methods", "Reviewers", sprintf("%s reviewers, independently", c("two", "three", "four", "five")[min(F$n_rev, 5) - 1]))
  oc <- F$outcomes_df; pk <- tryCatch(wr_primary(F$outline), error = function(e) NA_character_)
  for (k in names(F$pools %||% list())) { P <- F$pools[[k]]; if (is.null(P) || !is.finite(P$est %||% NA)) next
    nm <- as.character(oc$name[match(k, as.character(oc$oid))]); if (is.na(nm)) next
    prop <- P$sm %in% c("PLOGIT", "PFT", "PAS", "PRAW", "PLN"); d <- if (prop) 3 else NULL
    txt <- sprintf("%s %s (95%% CI %s; %d studies%s%s)", P$sm, wr_f(P$est, d), wr_ci(P$lo, P$hi, d), as.integer(P$k), if (!prop && is.finite(P$p %||% NA)) paste0("; ", wr_p(P$p)) else "", if (is.finite(P$i2 %||% NA)) sprintf("; I\u00b2 = %s%%", wr_f(P$i2, 0)) else "")
    add(c("results", "discussion", if (identical(k, pk)) "conclusions"), paste0(nm, if (identical(k, pk)) " (primary)" else ""), txt) }
  out
}

# ------------------------------------------------------------------------------------------------------------------ server
wr_png_dim <- function(path) { b <- readBin(path, "raw", 32); c(w = sum(as.integer(b[17:20]) * 256^(3:0)), h = sum(as.integer(b[21:24]) * 256^(3:0))) }

wr_server <- function(input, output, session, ctx, fit, figs = new.env(), ai = NULL) {
  S <- ctx$S
  info <- reactiveVal(list()); figmap <- reactiveVal(list()); tabmap <- reactiveVal(list()); wr_ver <- reactiveVal(0L); sent_ver <- reactiveVal(-1L)
  exp <- reactiveVal(NULL); fig_cache <- new.env(); in_write <- reactive(identical(input$mode, "write"))

  # ---- what the project holds
  studies <- reactive({
    ids <- ctx$cn()$ma_ids; if (!length(ids)) return(data.frame(id = integer(), study = character(), stringsAsFactors = FALSE))
    a <- S$records[match(ids, S$records$id), ]
    nm <- vapply(seq_along(ids), function(i) { r <- S$ft[S$ft$id == ids[i], ]; if (nrow(r) && nzchar(r$study[1])) r$study[1] else scr_default_study(a$authors[i], a$year[i]) }, "")
    d <- data.frame(id = ids, study = nm, stringsAsFactors = FALSE); d[order(tolower(d$study)), , drop = FALSE]
  })
  extras <- reactive({ req(in_write()); f <- tryCatch(fit(), error = function(e) NULL); wr_extras(f) })
  wrs_all <- reactive(tryCatch(jsonlite::fromJSON(S$wrs %||% "", simplifyVector = FALSE), error = function(e) list()))
  supp_state <- reactive({ s <- wrs_all(); list(sel = as.character(unlist(s$sel)), search = s$search %||% list(), loc = s$loc %||% list(), own = s$own %||% list(), sent = s$sent %||% list(), queue = as.character(unlist(s$queue))) })
  supp_set <- function(sel = NULL, search = NULL, loc = NULL, own = NULL, outline = NULL, sent = NULL, queue = NULL) {
    s <- tryCatch(jsonlite::fromJSON(isolate(S$wrs) %||% "", simplifyVector = FALSE), error = function(e) list())
    if (!is.null(sel)) s$sel <- as.list(sel); if (!is.null(search)) s$search <- search; if (!is.null(loc)) s$loc <- loc
    if (!is.null(own)) s$own <- own; if (!is.null(outline)) s$outline <- outline; if (!is.null(sent)) s$sent <- sent; if (!is.null(queue)) s$queue <- as.list(queue)
    S$wrs <- as.character(jsonlite::toJSON(s, auto_unbox = TRUE, null = "null"))
  }
  outline <- reactive(wr_outline(wrs_all(), S$outcomes))

  # ---- references: the library (records of the review and your own), the details read from Crossref, the references you add
  wrs_set <- function(key, val) { s <- tryCatch(jsonlite::fromJSON(isolate(S$wrs) %||% "", simplifyVector = FALSE), error = function(e) list()); s[[key]] <- val
    S$wrs <- as.character(jsonlite::toJSON(s, auto_unbox = TRUE, null = "null")) }
  ref_lib <- reactive({ req(in_write()); s <- wrs_all(); inc <- tryCatch(ctx$cn()$included_ids, error = function(e) integer())
    wr_ref_library(S$records, inc, s$refs %||% list(), s$refmeta %||% list()) })
  observe({ req(in_write(), sent_ver() >= 0L); session$sendCustomMessage("wr_refs", list(lib = unname(ref_lib()))) })
  # a cited record without volume and pages: read once from Crossref by its DOI, and kept in the project
  observeEvent(input$wr_ref_need, {
    ids <- utils::head(as.character(unlist(input$wr_ref_need$ids)), 8); s <- wrs_all(); meta <- s$refmeta %||% list(); recs <- S$records; ch <- FALSE
    for (id in ids) { if (!is.null(meta[[id]])) next
      rid <- suppressWarnings(as.integer(sub("^r", "", id))); d <- as.character(recs$doi[match(rid, recs$id)])
      x <- if (length(d) && !is.na(d) && nzchar(d)) wr_crossref(d) else NULL
      meta[[id]] <- if (is.null(x)) list(ok = FALSE) else list(ok = TRUE, j = x$j, ja = x$ja, v = x$v, n = x$n, p = x$p); ch <- TRUE }
    if (ch) wrs_set("refmeta", meta)
  })
  observeEvent(input$wr_ref_add, {
    x <- input$wr_ref_add; own <- wrs_all()$refs %||% list()
    if (is.null(x$fields)) {
      r <- withProgress(message = "Looking up the DOI", value = 0.5, wr_crossref(x$doi %||% ""))
      if (is.null(r)) { showNotification("This DOI was not found. Check it, or type the reference by hand.", type = "warning", duration = 7); return() }
    } else {
      f <- x$fields; g <- function(k) trimws(as.character(f[[k]] %||% ""))
      r <- list(a = wr_parse_authors(g("a")), t = sub("\\.$", "", g("t")), j = g("j"), ja = g("j"), y = g("y"), v = g("v"), n = g("n"), p = g("p"), doi = g("doi"), url = g("url"), pub = g("pub"), ty = if (nzchar(g("ty"))) g("ty") else "article")
      if (!nzchar(r$t)) { showNotification("Write the title first.", type = "warning"); return() }
    }
    id <- if (nzchar(x$id %||% "") && !is.null(own[[x$id]])) x$id else paste0("u", format(as.numeric(Sys.time()) * 1000, scientific = FALSE))
    own[[id]] <- r; wrs_set("refs", own)
    session$sendCustomMessage("wr_ref_added", list(id = id, cite = isTRUE(x$cite)))
  })
  observeEvent(input$wr_ref_del, { id <- as.character(input$wr_ref_del$id %||% ""); own <- wrs_all()$refs %||% list(); own[[id]] <- NULL; wrs_set("refs", own) })
  # every outcome pooled in the background, with the settings saved for it in the Forest plot
  fit_cache <- new.env()
  fits <- reactive({ req(in_write()); tryCatch(wr_fit_all(S, studies(), fit_cache), error = function(e) list()) })
  # GRADE ratings, read from the GRADE state saved in the project (so they are there even when GRADE was not opened in this session)
  grade_now <- reactive({
    st <- if (nzchar(S$grade %||% "")) tryCatch(jsonlite::fromJSON(S$grade, simplifyVector = FALSE), error = function(e) NULL) else NULL
    out <- list(); doms <- c("rob", "inc", "ind", "imp", "pub")
    for (z in st$o %||% list()) {
      nm <- trimws(as.character(z$name %||% "")); if (!nzchar(nm)) next
      rated <- all(vapply(doms, function(d) nzchar(as.character(z[[d]] %||% "")), TRUE))
      o <- list(design = z$design %||% GRADE_DESIGN_RCT); for (d in c(doms, "large", "dose", "conf")) o[[d]] <- suppressWarnings(as.numeric(z[[d]] %||% 0))
      down <- unname(GRADE_DOMAINS[doms[vapply(doms, function(d) isTRUE(o[[d]] > 0), TRUE)]])
      out[[length(out) + 1]] <- list(name = nm, rated = rated, cert = if (rated) tryCatch(grade_cert_of(o), error = function(e) "") else "", design = o$design, down = down)
    }
    out
  })

  facts <- reactive({
    req(in_write())
    FT <- fits(); OL <- outline(); pk <- wr_primary(OL)
    f <- if (!is.na(pk) && isTRUE(FT[[pk]]$ok)) FT[[pk]] else { f0 <- tryCatch(fit(), error = function(e) NULL); if (isTRUE(f0$ok)) f0 else NULL }
    if (!is.null(f) && is.null(f$p$bias)) f$p$bias <- "Egger"
    pools <- lapply(Filter(function(z) isTRUE(z$ok), FT), wr_pool)
    rows <- if (!is.null(ctx$reg$rb_rows)) tryCatch(ctx$reg$rb_rows(), error = function(e) list()) else list()
    tc <- S$tcols; ttl <- function(t) { z <- tc[tc$tbl == t, , drop = FALSE]; if (!nrow(z)) character() else dc_col_title(z$label, z$type, z$unit) }
    # only the characteristics actually filled in for the studies of the meta-analysis, by their plain names
    used <- function(t) { z <- tc[tc$tbl == t, , drop = FALSE]; ch <- S$chars; ids <- ctx$cn()$ma_ids; if (!nrow(z) || is.null(ch) || !nrow(ch)) return(character())
      ch <- ch[ch$id %in% ids, , drop = FALSE]; keep <- vapply(z$key, function(k) !is.null(ch[[k]]) && any(nzchar(trimws(as.character(ch[[k]][!is.na(ch[[k]])])))), TRUE)
      lab <- as.character(z$label[keep]); lab[!grepl("subgroup|notes?$", tolower(lab))] }
    kinds <- unlist(lapply(c("raw1", "raw2"), function(cl) vapply(as.character(S$data[[cl]]), function(x) if (nzchar(x)) (tryCatch(jsonlite::fromJSON(x, simplifyVector = FALSE)$k, error = function(e) "") %||% "") else "", "")))
    fm <- figmap(); tm <- tabmap()
    P <- wr_pool(f)
    fmt <- wr_fmt_full((info()$fmt) %||% list())
    an_oc <- { r <- tryCatch(ctx$raw(), error = function(e) NULL); if (!is.null(r$oid)) as.character(S$outcomes$name[match(as.character(r$oid), as.character(S$outcomes$oid))]) else "" }
    list(name = S$name, outline = OL, pools = pools, authors = paper_authors(), an_outcome = if (length(an_oc) && !is.na(an_oc)) an_oc else "", fits = Filter(function(z) isTRUE(z$ok), FT), outcomes_df = S$outcomes, grade = grade_now(), fmt = fmt, own = supp_state()$own, prospero = trimws(S$prospero %||% ""), q = S$q, srch = S$srch, proto = S$proto, sources = S$sources, sdates = S$sdates, cn = ctx$cn(), n_rev = ctx$n_rev(), rb = rows, fit = f, pool = P, extras = wr_extras(f),
         km = tryCatch(session$userData$km_text(), error = function(e) NULL), ev = tryCatch(session$userData$ev_args_used(), error = function(e) NULL),
         sg = tryCatch(session$userData$sg_result(), error = function(e) NULL), mr = tryCatch(session$userData$mr_result(), error = function(e) NULL),
         t1 = ttl("t1"), t2 = ttl("t2"), t1_used = used("t1"), t2_used = used("t2"), years = S$records$year[match(ctx$cn()$ma_ids, S$records$id)], outcomes = as.character(S$outcomes$name), n_med = sum(grepl("^med", kinds)), n_se = sum(kinds %in% c("mean_se", "mean_ci")),
         grade_txt = { g <- Filter(function(z) isTRUE(z$rated), grade_now()); if (length(g)) g[[1]]$name else "" },
         rver = paste(R.version$major, R.version$minor, sep = "."), mver = as.character(utils::packageVersion("meta")),
         supp = supp_state()$sel, has_prisma = !is.null(fm$prisma), has_forest = !is.null(fm$forest), has_robfig = !is.null(fm$rob), has_t1 = !is.null(tm$t1), has_t2 = !is.null(tm$t2), prisma_avail = fig_ok("prisma"),
         figno = fm, tabno = tm)
  })

  # ---- tables, built from the project
  tbl_html <- function(head, rows, cap, key) {
    th <- paste0("<tr>", paste0("<th>", wr_esc(head), "</th>", collapse = ""), "</tr>")
    tr <- vapply(rows, function(r) paste0("<tr>", paste0("<td>", wr_esc(r), "</td>", collapse = ""), "</tr>"), "")
    sprintf('<p class="wr-cap" data-kind="Table"><b class="wr-cn">Table</b> <span class="wr-capt">%s</span></p><table class="wr-t"><thead>%s</thead><tbody>%s</tbody></table>', wr_esc(cap), th, paste(tr, collapse = ""))
  }
  char_table <- function(t, cap) {
    st <- studies(); tc <- S$tcols; cols <- tc[tc$tbl == t, , drop = FALSE]
    if (!nrow(st) || !nrow(cols)) return(NULL)
    ch <- S$chars; for (k in setdiff(cols$key, names(ch))) ch[[k]] <- ""
    rows <- lapply(seq_len(nrow(st)), function(i) { r <- ch[ch$id == st$id[i], , drop = FALSE]; c(st$study[i], vapply(cols$key, function(k) { v <- if (nrow(r)) r[[k]][1] else ""; if (is.na(v)) "" else as.character(v) }, "")) })
    tbl_html(c("Study", dc_col_title(cols$label, cols$type, cols$unit)), rows, cap, t)
  }
  rob_table_html <- function(F) {
    r <- F$rb; if (!length(r)) return(NULL)
    rows <- lapply(r, function(x) { tool <- RB_TOOL_NAME[[x$tool]]
      if (x$tool == "nos") c(x$name, tool, if (!is.null(x$nos)) c(sprintf("Selection %d", x$nos$sel), sprintf("Comparability %d", x$nos$comp), sprintf("Outcome %d", x$nos$out), "", "", ""), if (!is.null(x$nos)) sprintf("%d/9 stars", x$nos$total) else "")
      else { lv <- as.character(x$levels); lv[is.na(lv)] <- "-"; c(x$name, tool, c(lv, rep("", 6 - length(lv))), if (is.na(x$overall)) "-" else x$overall) } })
    tbl_html(c("Study", "Tool", paste0("D", 1:6), "Overall"), rows, "Risk-of-bias judgments by study and domain. D1 to D6 are the domains of the tool used (RoB 2 has D1 to D5). For the Newcastle-Ottawa Scale the stars are shown.", "t_rob")
  }
  main_table_html <- function(F) {
    P <- F$pool; if (is.null(P)) return(NULL)
    eff <- toupper(P$sm); prop <- P$sm %in% c("PLOGIT", "PFT", "PAS", "PRAW", "PLN")
    tbl_html(c("Model", "Studies", "Participants", eff, "95% CI", "p value", "I² (%)", "τ²", "Q p value"),
      list(c(if (P$rand) "Random-effects" else "Common-effect", as.character(P$k), if (is.finite(P$n) && P$n > 0) wr_n(P$n) else "-", wr_f(P$est, if (prop) 3 else 2), sprintf("%s to %s", wr_f(P$lo, if (prop) 3 else 2), wr_f(P$hi, if (prop) 3 else 2)),
             if (prop) "-" else wr_pv_plain(P$p), wr_f(P$i2, 0), wr_f(P$tau2, 3), wr_pv_plain(P$pq))), "Pooled result of the meta-analysis.", "t_main")
  }
  tables <- reactive({ F <- facts(); list(t_t1 = char_table("t1", "Characteristics of the included studies."), t_t2 = char_table("t2", "Baseline characteristics of the patients in the included studies."), t_rob = rob_table_html(F), t_main = main_table_html(F)) })

  # ---- figures: one forest plot, leave-one-out and funnel plot per outcome (drawn from the project, so they always match it),
  # the PRISMA flow chart and the risk-of-bias figure of their steps, and the figures you sent from Analysis or Risk of bias
  fig_cache <- new.env()
  dev_png <- function(file, w, h, res) ragg::agg_png(file, width = w, height = h, units = "in", res = res)
  fit_fig <- function(f, kind, nm, primary) {
    P <- wr_pool(f); eff <- WR_SM[[P$sm]] %||% "effect"; mod <- if (f$p$model == "common") "common-effect" else "random-effects"
    code <- f$code[[kind]]; sig <- wr_hash(paste(kind, code, f$code$model, paste(unlist(f$env$dat), collapse = "|")))
    switch(kind,
      forest = list(title = sprintf("Forest plot: %s", nm), ok = TRUE, sig = sig, draw = function(file, res) { dev_png(file, f$w, f$h, res); on.exit(grDevices::dev.off()); eval(parse(text = code), f$env) },
        caption = sprintf("Forest plot of %s: pooled %s (%s model). Squares show the estimate of each study with its 95%% confidence interval, and the diamond shows the pooled estimate.", wr_lc1(nm), eff, mod)),
      loo = list(title = sprintf("Leave-one-out: %s", nm), ok = f$k >= 3, why = "Needs at least three studies.", sig = sig, draw = function(file, res) { dev_png(file, f$loo_w, f$loo_h, res); on.exit(grDevices::dev.off()); eval(parse(text = code), f$env) },
        caption = sprintf("Leave-one-out analysis of %s. Each row shows the pooled estimate when that study is left out.", wr_lc1(nm))),
      funnel = list(title = sprintf("Funnel plot: %s", nm), ok = f$k >= 3, why = "Needs at least three studies.", sig = sig, draw = function(file, res) { dev_png(file, 5.8, 5.3, res); on.exit(grDevices::dev.off()); eval(parse(text = code), f$env) },
        caption = sprintf("Funnel plot of the studies of %s. Each dot is a study, and the dashed lines mark the expected 95%% limits if there were no small-study effects.", wr_lc1(nm))))
  }
  fig_catalog <- reactive({
    out <- list(); FT <- fits(); OL <- outline(); pk <- wr_primary(OL); oc <- S$outcomes
    reg <- function(k, title, why) { z <- figs[[k]]; if (is.null(z)) return(list(title = title, ok = FALSE, why = why))
      list(title = title, ok = isTRUE(tryCatch(z$ok(), error = function(e) FALSE)), why = why, sig = tryCatch(z$sig(), error = function(e) ""), draw = function(file, res) z$draw(file, res), caption = tryCatch(z$caption(), error = function(e) "")) }
    out$prisma <- reg("prisma", "PRISMA flow chart", "Import and screen your records first.")
    out$rob <- reg("rob", "Risk-of-bias figure (traffic light)", "Assess the studies in Risk of bias first.")
    for (k in OL$order) { f <- FT[[k]]; nm <- as.character(oc$name[match(k, as.character(oc$oid))]); if (is.na(nm)) next
      for (kind in c("forest", "loo", "funnel")) { id <- if (identical(k, pk)) kind else paste0(kind, "_", k)
        out[[id]] <- if (isTRUE(f$ok)) fit_fig(f, kind, nm, identical(k, pk)) else list(title = sprintf("%s: %s", c(forest = "Forest plot", loo = "Leave-one-out", funnel = "Funnel plot")[[kind]], nm), ok = FALSE, why = f$why %||% "Collect the numbers of at least two studies first.") } }
    for (sid in names(supp_state()$sent %||% list())) { z <- supp_state()$sent[[sid]]
      out[[paste0("s_", sid)]] <- list(title = z$title %||% "Figure", ok = nzchar(z$data %||% ""), why = "", sig = wr_hash(substr(z$data %||% "", 1, 4000)), caption = z$caption %||% "", data = z$data, w = z$w, h = z$h, sent = TRUE) }
    out
  })
  fig_ok <- function(k) isTRUE(fig_catalog()[[k]]$ok)
  FIG_KEYS <- c(prisma = "PRISMA flow chart", forest = "Forest plot", rob = "Risk-of-bias figure", loo = "Leave-one-out plot", funnel = "Funnel plot")
  fig_png <- function(k, res = 200) {
    z <- isolate(fig_catalog())[[k]]; if (is.null(z) || !isTRUE(z$ok)) return(NULL)
    if (!is.null(z$data)) return(list(src = z$data, w = as.numeric(z$w %||% 600), h = as.numeric(z$h %||% 400), sig = z$sig))
    ck <- paste(k, res, z$sig); if (!is.null(fig_cache[[ck]])) return(fig_cache[[ck]])
    p <- tempfile(fileext = ".png"); on.exit(unlink(p))
    ok <- tryCatch({ z$draw(p, res); file.exists(p) && file.size(p) > 100 }, error = function(e) FALSE)
    if (!ok) return(NULL)
    d <- wr_png_dim(p); out <- list(src = paste0("data:image/png;base64,", gsub("[\r\n]", "", jsonlite::base64_enc(readBin(p, "raw", file.size(p))))), w = unname(d[["w"]]) / res * 96, h = unname(d[["h"]]) / res * 96, sig = z$sig)
    fig_cache[[ck]] <- out; out
  }

  blocks <- reactive({
    F <- facts(); b <- wr_make_blocks(F); tb <- tables()
    lst <- lapply(b, function(x) list(id = x$id, sec = x$sec, kind = "text", title = x$title, ok = x$ok, why = x$why, html = x$html, hash = x$hash))
    tt <- c(t_t1 = "Table 1: study characteristics", t_t2 = "Table 2: patient characteristics", t_main = "Pooled result", t_rob = "Risk-of-bias table")
    for (k in names(tt)) lst[[length(lst) + 1]] <- list(id = k, sec = "tables", kind = "table", title = tt[[k]], ok = !is.null(tb[[k]]), why = c(t_t1 = "Fill in Table 1 in Data collection.", t_t2 = "Fill in Table 2 in Data collection.", t_main = "Run the analysis in Forest plot first.", t_rob = "Assess some studies in Risk of bias first.")[[k]],
                                                html = tb[[k]] %||% "", hash = wr_hash(tb[[k]] %||% ""))
    fc <- fig_catalog(); for (k in names(fc)) { z <- fc[[k]]; lst[[length(lst) + 1]] <- list(id = paste0("f_", k), key = k, sec = "figures", kind = "fig", title = z$title, ok = isTRUE(z$ok), why = z$why %||% "", sig = z$sig %||% "", caption = z$caption %||% "", sent = isTRUE(z$sent)) }
    lst
  })
  # a block that cannot be built never overwrites text already in the document
  observe({
    req(in_write(), sent_ver() >= 0L)
    session$sendCustomMessage("wr_blocks", list(blocks = unname(blocks())))
  })
  observeEvent(input$wr_fig_req, {
    x <- input$wr_fig_req; k <- sub("^f_", "", x$id %||% ""); z <- fig_catalog()[[k]]; if (is.null(z)) return()
    if (!isTRUE(z$ok)) { if (!identical(x$mode, "update")) showNotification(paste(z$title, "is not ready yet.", z$why %||% ""), type = "warning"); return() }
    withProgress(message = "Drawing the figure", value = 0.5, { r <- fig_png(k, 200) })
    if (is.null(r)) { showNotification("The figure could not be drawn.", type = "error"); return() }
    session$sendCustomMessage("wr_fig", list(id = paste0("f_", k), src = r$src, w = r$w, h = r$h, sig = r$sig, mode = x$mode %||% "insert", caption = z$caption %||% ""))
  })

  # ---- the page: load, save, numbers
  observe({
    req(in_write()); v <- wr_ver()
    if (!identical(isolate(sent_ver()), v)) {
      session$sendCustomMessage("wr_cfg", list(sections = unname(WR_SECTIONS), presets = c(all_presets(), list(custom = WR_PRESETS$custom)), defaults = WR_FMT_DEFAULTS))
      session$sendCustomMessage("wr_load", list(state = isolate(S$wr) %||% ""))
      sent_ver(v)
    }
  })
  # the Save button: the page as it is now goes into the project, and the project file is written to disk at once
  observeEvent(input$wr_save_now, {
    st <- input$wr_save_now$state; if (is.character(st) && nzchar(st)) S$wr <- st
    ok <- isTRUE(tryCatch(session$userData$save_project(), error = function(e) FALSE))
    session$sendCustomMessage("wr_saved", list(ok = ok, t = format(Sys.time(), "%H:%M")))
  })
  observeEvent(input$wr_state, { s <- input$wr_state; if (is.character(s) && !identical(s, S$wr)) S$wr <- s })
  observeEvent(input$wr_info, {
    x <- input$wr_info; mp <- function(z) { z <- z %||% list(); stats::setNames(lapply(z, function(i) as.integer(i$n)), vapply(z, function(i) as.character(i$key), "")) }
    nf <- mp(x$figs); nt <- mp(x$tabs); if (!identical(nf, figmap())) figmap(nf); if (!identical(nt, tabmap())) tabmap(nt); info(x)
  })
  api <- list(apply = function(p) { S$wr <- p$writing %||% ""; S$wrs <- p$writing_supp %||% ""; wr_ver(wr_ver() + 1L) })

  # ---- the supplement: what Ponderis builds and what you bring, in one ordered list
  supp_sel_id <- reactiveVal(NULL)
  supp_all <- reactive({ st <- supp_state(); wr_supp_items(st$sel, st$own) })
  output$wr_supp_pick <- renderUI({
    st <- supp_state(); items <- supp_all(); labs <- wr_supp_labels(items); cur <- supp_sel_id(); F <- tryCatch(facts(), error = function(e) NULL)
    srcs <- isolate(S$sources); ss <- isolate(st$search)
    row <- function(it, i) {
      lab <- sub("^Supplementary ", "", labs[[it$id]])
      sub_t <- if (it$own) switch(it$o$kind %||% "text", image = it$o$fname %||% "your image", table = "Your table", text = "Your text", file = sprintf("%s · %s", it$o$fname %||% "file", wr_size(it$o$size))) else it$help
      div(class = paste("wr2-si", if (identical(cur, it$id)) "on"), onclick = if (it$own) sprintf("Shiny.setInputValue('wr_supp_sel', '%s', {priority:'event'})", it$id) else NULL,
        span(class = "mv", tags$button(type = "button", title = "Move up", onclick = sprintf("event.stopPropagation();Shiny.setInputValue('wr_supp_move', {id:'%s', d:-1, r:Math.random()}, {priority:'event'})", it$id), HTML("&#9650;")),
          tags$button(type = "button", title = "Move down", onclick = sprintf("event.stopPropagation();Shiny.setInputValue('wr_supp_move', {id:'%s', d:1, r:Math.random()}, {priority:'event'})", it$id), HTML("&#9660;"))),
        span(class = "num", lab),
        if (it$own && identical(it$o$kind, "image") && nzchar(it$o$data %||% "")) tags$img(class = "thumb", src = it$o$data) else NULL,
        span(class = "t", tags$b(it$title), tags$small(sub_t)),
        span(class = paste("kind", if (it$own) "mine" else "auto"), if (it$own) "Yours" else "Ponderis"),
        tags$button(type = "button", class = "x", title = "Take it out of the supplement (you can add it back below)", onclick = sprintf("event.stopPropagation();Shiny.setInputValue('wr_supp_off', {id:'%s', r:Math.random()}, {priority:'event'})", it$id), HTML("&times;")),
        if (!it$own && it$id == "search" && nrow(srcs)) div(class = "wr-sp-in", onclick = "event.stopPropagation()", lapply(seq_len(nrow(srcs)), function(i) { nm <- srcs$name[i]
          tags$label(span(nm), tags$textarea(rows = 3, placeholder = "Paste the full search string here", onchange = sprintf("Shiny.setInputValue('wr_ss', {n: %s, v: this.value}, {priority: 'event'})", jsonlite::toJSON(nm, auto_unbox = TRUE)), ss[[nm]] %||% "")) })))
    }
    off <- Filter(function(z) !(z$id %in% st$sel), WR_SUPP)
    mine_off <- setdiff(names(st$own), st$sel)
    tagList(
      if (!length(items)) div(class = "wr2-empty", "Nothing in the supplement yet. Add an item of yours above, or one built from your project below.") else lapply(seq_along(items), function(i) row(items[[i]], i)),
      if (length(mine_off)) tagList(div(class = "wr2-cap wr2-cap2", "Yours, taken out"),
        lapply(mine_off, function(id) { o <- st$own[[id]]; div(class = "wr2-si add", onclick = sprintf("Shiny.setInputValue('wr_supp_pick', {id:'%s', on:true, r:Math.random()}, {priority:'event'})", id),
          span(class = "num", "+"), span(class = "t", tags$b(o$title %||% "Untitled"), tags$small(c(image = "Your image", table = "Your table", text = "Your text", file = "Your file")[[o$kind %||% "text"]])), span(class = "kind mine", "Add back"),
          tags$button(type = "button", class = "x", title = "Delete it for good", onclick = sprintf("event.stopPropagation();if(confirm('Delete this item for good? It cannot be brought back.'))Shiny.setInputValue('wr_supp_del', {id:'%s', r:Math.random()}, {priority:'event'})", id), HTML("&times;"))) })),
      if (length(off)) tagList(div(class = "wr2-cap wr2-cap2", "Can be added from your project"),
        lapply(off, function(it) div(class = "wr2-si add", onclick = sprintf("Shiny.setInputValue('wr_supp_pick', {id:'%s', on:true, r:Math.random()}, {priority:'event'})", it$id),
          span(class = "num", "+"), span(class = "t", tags$b(it$title), tags$small(it$help))))))
  })
  output$wr_supp_edit <- renderUI({
    id <- supp_sel_id(); st <- supp_state(); o <- if (!is.null(id)) st$own[[id]] else NULL
    if (is.null(o)) return(NULL)
    labs <- wr_supp_labels(supp_all()); k <- o$kind %||% "text"
    upd <- function(field) sprintf("Shiny.setInputValue('wr_supp_upd', {id:'%s', f:'%s', v:this.value, r:Math.random()}, {priority:'event'})", id, field)
    div(class = "wr2-card wr2-sedit",
      div(class = "wr2-sehead", span(class = "num", sub("^Supplementary ", "", labs[[id]] %||% "")), tags$b(labs[[id]] %||% ""),
        if (k %in% c("image", "file")) tags$button(type = "button", class = "wr2-pill", onclick = sprintf("wrSuppAdd('%s', '%s')", k, id), if (k == "image") "Replace image" else "Replace file"),
        tags$button(type = "button", class = "wr2-pill red", onclick = sprintf("if(confirm('Delete this item for good? It cannot be brought back.'))Shiny.setInputValue('wr_supp_del', {id:'%s', r:Math.random()}, {priority:'event'})", id), "Delete"),
        tags$button(type = "button", class = "wr2-pill", onclick = "Shiny.setInputValue('wr_supp_sel', '', {priority:'event'})", "Done")),
      div(class = "wr2-segrid",
        if (k == "image") div(class = "wr2-imgprev", if (nzchar(o$data %||% "")) tags$img(src = o$data) else span("No image yet"))
        else if (k == "table") tags$label(class = "wr2-fl", span("Table: paste from Excel (tab separated) or type, one row per line, cells separated by tabs or |"), tags$textarea(rows = 8, onchange = upd("body"), o$body %||% ""))
        else if (k == "text") tags$label(class = "wr2-fl", span("Text: an empty line starts a new paragraph; a line that starts with # is a heading"), tags$textarea(rows = 10, onchange = upd("body"), o$body %||% ""))
        else div(class = "wr2-file", tags$b(o$fname %||% "No file yet"), span(wr_size(o$size)), span("Listed in the supplement as an appendix and downloaded with “Your files (.zip)”.")),
        div(class = "wr2-sefields",
          tags$label(class = "wr2-fl", span("Title"), tags$input(type = "text", value = o$title %||% "", onchange = upd("title"))),
          tags$label(class = "wr2-fl", span("Caption"), tags$textarea(rows = 3, onchange = upd("caption"), o$caption %||% "")),
          tags$label(class = "wr2-fl", span("Note under it (optional)"), tags$input(type = "text", value = o$note %||% "", onchange = upd("note"))))))
  })
  own_mut <- function(fun) { st <- isolate(supp_state()); own <- st$own; sel <- st$sel; r <- fun(own, sel); supp_set(sel = r$sel %||% sel, own = r$own %||% own) }
  observeEvent(input$wr_supp_pick, { x <- input$wr_supp_pick; cur <- supp_state()$sel; supp_set(sel = if (isTRUE(x$on)) union(cur, x$id) else setdiff(cur, x$id)) })
  observeEvent(input$wr_supp_off, { x <- input$wr_supp_off; supp_set(sel = setdiff(supp_state()$sel, x$id)) })
  observeEvent(input$wr_supp_move, { x <- input$wr_supp_move; sel <- supp_state()$sel; i <- match(x$id, sel); j <- i + as.integer(x$d)
    if (!is.na(i) && j >= 1 && j <= length(sel)) { sel[c(i, j)] <- sel[c(j, i)]; supp_set(sel = sel) } })
  observeEvent(input$wr_supp_sel, { v <- input$wr_supp_sel; supp_sel_id(if (nzchar(v %||% "")) v else NULL) })
  observeEvent(input$wr_supp_add, {
    x <- input$wr_supp_add; k <- x$kind %||% "text"; if (!k %in% names(WR_OWN_KIND)) return()
    if (k %in% c("image", "file") && nzchar(x$data %||% "") && nchar(x$data) > 14e6) { showNotification("This file is too big for the supplement (at most about 10 MB).", type = "warning"); return() }
    own_mut(function(own, sel) {
      id <- if (nzchar(x$id %||% "") && !is.null(own[[x$id]])) x$id else paste0("u_", format(as.numeric(Sys.time()) * 1000, scientific = FALSE), sample(100:999, 1))
      o <- own[[id]] %||% list(kind = k, title = switch(k, image = sub("\\.[A-Za-z0-9]+$", "", x$name %||% "My figure"), table = "My table", text = "My text", file = sub("\\.[A-Za-z0-9]+$", "", x$name %||% "My file")), caption = "", note = "", body = "")
      if (k %in% c("image", "file")) { o$data <- x$data %||% ""; o$fname <- x$name %||% ""; o$size <- as.numeric(x$size %||% 0); o$w <- as.numeric(x$w %||% 0); o$h <- as.numeric(x$h %||% 0); o$mime <- x$mime %||% "" }
      own[[id]] <- o; supp_sel_id(id)
      list(own = own, sel = if (id %in% sel) sel else c(sel, id))
    })
  })
  observeEvent(input$wr_supp_upd, { x <- input$wr_supp_upd; if (!x$f %in% c("title", "caption", "note", "body")) return()
    own_mut(function(own, sel) { if (!is.null(own[[x$id]])) own[[x$id]][[x$f]] <- substr(as.character(x$v %||% ""), 1, 60000); list(own = own) }) })
  observeEvent(input$wr_supp_del, { x <- input$wr_supp_del
    own_mut(function(own, sel) { own[[x$id]] <- NULL; list(own = own, sel = setdiff(sel, x$id)) }); if (identical(supp_sel_id(), x$id)) supp_sel_id(NULL) })
  observeEvent(input$wr_ss, { x <- input$wr_ss; s <- supp_state()$search; s[[x$n]] <- x$v; supp_set(search = s) })
  observeEvent(input$wr_pl, { x <- input$wr_pl; s <- supp_state()$loc; s[[x$i]] <- x$v; supp_set(loc = s) })
  output$wr_dl_files <- downloadHandler(function() paste0(gsub("[^A-Za-z0-9]+", "-", S$name %||% "review"), "-supplement-files.zip"), function(file) {
    st <- supp_state(); items <- wr_supp_items(st$sel, st$own); labs <- wr_supp_labels(items); d <- tempfile("suppfiles"); dir.create(d)
    for (it in Filter(function(z) z$own && z$o$kind %in% c("image", "file") && nzchar(z$o$data %||% ""), items)) {
      ext <- tools::file_ext(it$o$fname %||% ""); if (!nzchar(ext)) ext <- if (it$o$kind == "image") "png" else "bin"
      nm <- paste0(gsub("[^A-Za-z0-9]+", "_", sub("^Supplementary ", "", labs[[it$id]])), "_", gsub("[^A-Za-z0-9._-]+", "_", sub("\\.[A-Za-z0-9]+$", "", it$o$fname %||% it$title)), ".", ext)
      writeBin(jsonlite::base64_dec(sub("^data:[^,]*,", "", it$o$data)), file.path(d, nm))
    }
    if (!length(list.files(d))) writeLines("No files of yours in the supplement yet.", file.path(d, "README.txt"))
    old <- setwd(d); on.exit(setwd(old)); if (requireNamespace("zip", quietly = TRUE)) zip::zip(file, list.files(d)) else utils::zip(file, list.files(d), flags = "-q")
  }, contentType = "application/zip")

  own_html <- function(it, lab) {
    o <- it$o; cap <- sprintf('<p class="wr-sh"><b>%s.</b> %s</p>', wr_esc(lab), wr_esc(paste(c(o$title, o$caption)[nzchar(c(o$title %||% "", o$caption %||% ""))], collapse = ". ")))
    note <- if (nzchar(o$note %||% "")) sprintf('<p class="wr-snote">%s</p>', wr_esc(o$note)) else ""
    switch(o$kind %||% "text",
      image = if (!nzchar(o$data %||% "")) paste0(cap, '<p class="wr-miss-p">Add the image.</p>') else paste0(sprintf('<figure class="wr-fig"><img src="%s" data-w="%d" data-h="%d"></figure>', o$data, as.integer(o$w %||% 600), as.integer(o$h %||% 400)), cap, note),
      table = { lines <- strsplit(o$body %||% "", "\n", fixed = TRUE)[[1]]; lines <- lines[nzchar(trimws(lines))]
        if (!length(lines)) paste0(cap, '<p class="wr-miss-p">Type or paste the table.</p>') else {
          cells <- lapply(lines, function(l) trimws(strsplit(l, if (grepl("\t", l)) "\t" else "|", fixed = TRUE)[[1]]))
          tr <- vapply(seq_along(cells), function(i) paste0("<tr>", paste0(if (i == 1) "<th>" else "<td>", wr_esc(cells[[i]]), if (i == 1) "</th>" else "</td>", collapse = ""), "</tr>"), "")
          paste0(cap, '<table class="wr-t"><thead>', tr[1], "</thead><tbody>", paste(tr[-1], collapse = ""), "</tbody></table>", note) } },
      text = { paras <- strsplit(o$body %||% "", "\n\\s*\n")[[1]]; paras <- paras[nzchar(trimws(paras))]
        paste0(cap, if (!length(paras)) '<p class="wr-miss-p">Type the text.</p>' else paste(vapply(paras, function(x) if (startsWith(trimws(x), "#")) sprintf("<h3>%s</h3>", wr_esc(trimws(sub("^#+", "", trimws(x))))) else sprintf("<p>%s</p>", gsub("\n", "<br>", wr_esc(x))), ""), collapse = ""), note) },
      file = paste0(sprintf('<p class="wr-sh"><b>%s.</b> %s</p>', wr_esc(lab), wr_esc(o$title %||% "")), sprintf("<p>%s%s</p>", wr_esc(o$fname %||% ""), if (nzchar(o$caption %||% "")) paste0(". ", wr_esc(o$caption)) else ""), note))
  }

  supp_item <- function(it, F) {
    lab <- wr_supp_label(F$supp, it$id, F$own %||% list()); st <- supp_state()
    cap <- function(txt) sprintf('<p class="wr-sh"><b>%s.</b> %s</p>', wr_esc(lab), wr_esc(txt))
    miss <- function(msg) paste0(cap(it$title), sprintf('<p class="wr-miss-p">%s</p>', wr_esc(msg)))
    body <- switch(it$id,
      search = { sr <- sr_parse(S$srch); if (length(sr$runs)) return(paste0(cap(it$title), sub("^<table>", '<table class="wr-t">', sr_runs_html(sr)),
          '<p class="wr-miss-p" style="font-style:normal">From the searches marked as used in Search strategy, with the exact string run in each database.</p>'))
        s <- F$sources; if (!nrow(s)) return(miss("Import your searches in Screening first.")); ss <- st$search
        paste0(cap(it$title), paste(vapply(s$name, function(n) sprintf('<p><b>%s</b></p><p class="wr-code">%s</p>', wr_esc(n), if (nzchar(ss[[n]] %||% "")) gsub("\n", "<br>", wr_esc(ss[[n]])) else '<span class="wr-ph">[paste the search string]</span>'), ""), collapse = "")) },
      prisma = { rows <- vapply(WR_PRISMA, function(z) { loc <- st$loc[[z[1]]] %||% wr_cap(z[4]); if (z[4] == "title") loc <- st$loc[[z[1]]] %||% "Title page"
          sprintf('<tr><td>%s</td><td>%s</td><td>%s</td><td><input type="text" value="%s" onchange="Shiny.setInputValue(\'wr_pl\', {i: \'%s\', v: this.value}, {priority: \'event\'})"></td></tr>', z[1], wr_esc(z[2]), wr_esc(z[3]), wr_esc(loc), z[1]) }, "")
        paste0(cap(it$title), '<table class="wr-t"><thead><tr><th>Item</th><th>Topic</th><th>Checklist item</th><th>Location where reported</th></tr></thead><tbody>', paste(rows, collapse = ""), "</tbody></table>") },
      excluded = { d <- S$dec[S$dec$stage == "ft" & S$dec$decision == "exclude", , drop = FALSE]; if (!nrow(d)) return(miss("No full-text report has been excluded yet."))
        d <- d[order(d$reviewer != "(resolved)"), , drop = FALSE]; d <- d[!duplicated(d$id), , drop = FALSE]; r <- S$records[match(d$id, S$records$id), ]
        stt <- tryCatch(scr_status(d$id, S$dec, "ft", S$reviewers, ctx$n_rev()), error = function(e) NULL); if (!is.null(stt)) { keep <- as.character(d$id) %in% names(stt)[stt == "exclude"]; d <- d[keep, , drop = FALSE]; r <- r[keep, , drop = FALSE] }
        if (!nrow(d)) return(miss("No full-text report has been excluded yet."))
        rows <- vapply(seq_len(nrow(d)), function(i) sprintf("<tr><td>%s</td><td>%s</td><td>%s</td></tr>", wr_esc(scr_default_study(r$authors[i], r$year[i])), wr_esc(r$title[i]), wr_esc(if (nzchar(d$reason[i])) d$reason[i] else "No reason given")), "")
        paste0(cap(it$title), '<table class="wr-t"><thead><tr><th>Study</th><th>Title</th><th>Reason for exclusion</th></tr></thead><tbody>', paste(rows, collapse = ""), "</tbody></table>") },
      chars = { a <- char_table("t1", "Study characteristics"); b <- char_table("t2", "Patient characteristics"); if (is.null(a) && is.null(b)) return(miss("Fill in Table 1 and Table 2 in Data collection first."))
        paste0(cap(it$title), gsub('<p class="wr-cap".*?</p>', "", paste0(a %||% "", b %||% ""))) },
      rob = { h <- rob_table_html(F); if (is.null(h)) return(miss("Assess some studies in Risk of bias first.")); paste0(cap(it$title), sub('<p class="wr-cap".*?</p>', "", h)) },
      { k <- c(loo = "loo", funnel = "funnel", robfig = "rob")[[it$id]]
        if (!fig_ok(k)) return(miss(sprintf("The %s is not ready yet. Make it in its own mode first.", tolower(FIG_KEYS[[k]]))))
        r <- fig_png(k, 150); if (is.null(r)) return(miss("The figure could not be drawn."))
        paste0(sprintf('<figure class="wr-fig"><img src="%s" width="%d" data-w="%d" data-h="%d"></figure>', r$src, as.integer(min(r$w, 640)), as.integer(r$w), as.integer(r$h)), cap(it$title)) })
    body
  }
  output$wr_supp_ui <- renderUI({
    req(in_write()); F <- facts(); sel <- F$supp
    if (!length(sel)) return(div(class = "wr-supp-empty", tags$b("Nothing in the supplement yet"), span("Add an item on the left and the supplement appears here.")))
    items <- supp_all(); labs <- wr_supp_labels(items)
    parts <- lapply(items, function(it) tryCatch(if (it$own) own_html(it, labs[[it$id]]) else supp_item(it, F), error = function(e) sprintf('<p class="wr-miss-p">%s could not be built: %s</p>', wr_esc(it$title), wr_esc(conditionMessage(e)))))
    HTML(sprintf('<div id="wr_supp_page" class="wr-page wr-supp-page" data-title="Supplementary material"><h2 class="wr-h wr-sh1">Supplementary material</h2>%s</div>', paste(vapply(parts, function(x) paste0('<div class="wr-sitem">', x, "</div>"), ""), collapse = '<hr class="wr-pbk">')))
  })

  # ---- the outline: the story of the paper
  ol_set <- function(fun) { o <- isolate(outline()); o <- fun(o); supp_set(outline = list(msg = o$msg, order = as.list(o$order), role = o$role, rep = o$rep)) }
  observeEvent(input$wr_ol, { x <- input$wr_ol
    ol_set(function(o) {
      if (!is.null(x$msg)) o$msg <- substr(as.character(x$msg), 1, 600)
      if (!is.null(x$move)) { i <- match(as.character(x$move), o$order); j <- i + as.integer(x$d %||% 0); if (!is.na(i) && j >= 1 && j <= length(o$order)) o$order[c(i, j)] <- o$order[c(j, i)] }
      if (!is.null(x$role)) { k <- as.character(x$role); v <- as.character(x$v %||% "s"); if (v == "p") for (z in o$order) if (identical(o$role[[z]], "p")) o$role[[z]] <- "s"; o$role[[k]] <- v }
      if (!is.null(x$rep)) o$rep[[as.character(x$rep)]] <- isTRUE(x$v)
      o })
  })
  output$wr_outline_ui <- renderUI({
    req(in_write()); OL <- outline(); oc <- S$outcomes; F <- tryCatch(facts(), error = function(e) NULL)
    nm <- function(k) { i <- match(k, as.character(oc$oid)); if (is.na(i)) k else as.character(oc$name[i]) }
    col <- function(k) dc_col(as.integer(k))[1]
    js <- function(obj) sprintf("Shiny.setInputValue('wr_ol', %s, {priority:'event'})", obj)
    orow <- function(k, i) { r <- OL$role[[k]] %||% "s"; P <- F$pools[[k]]
      div(class = "wr2-orow",
        span(class = "mv", tags$button(type = "button", title = "Move up", onclick = js(sprintf("{move:'%s', d:-1, r:Math.random()}", k)), HTML("&#9650;")), tags$button(type = "button", title = "Move down", onclick = js(sprintf("{move:'%s', d:1, r:Math.random()}", k)), HTML("&#9660;"))),
        span(class = "dot", style = paste0("background:", col(k))), span(class = "t", tags$b(nm(k)), tags$small(if (is.null(P)) "Too few studies with numbers yet" else sprintf("%s %s (95%% CI %s), %d studies", P$sm, wr_f(P$est), wr_ci(P$lo, P$hi), P$k))),
        div(class = "wr2-segmini", lapply(list(c("p", "Primary"), c("s", "Secondary"), c("x", "Not reported")), function(z) tags$button(type = "button", class = if (identical(r, z[1])) "on", onclick = js(sprintf("{role:'%s', v:'%s', r:Math.random()}", k, z[1])), z[2])))) }
    ck <- function(k, lab, src) tags$label(class = "wr2-ck", tags$input(type = "checkbox", checked = if (isTRUE(OL$rep[[k]])) NA else NULL, onchange = js(sprintf("{rep:'%s', v:this.checked, r:Math.random()}", k))), span(lab), tags$small(src))
    mv <- if (!is.null(F)) wr_moves(F) else list(); secs <- c(intro = "Introduction", methods = "Methods", results = "Results", discussion = "Discussion", conclusions = "Conclusions")
    srcl <- c(project = "drafted from your project", you = "you write", evidence = "you write · Evidence arguments")
    okmap <- tryCatch({ bl <- blocks(); stats::setNames(vapply(bl, function(z) isTRUE(z$ok), TRUE), vapply(bl, function(z) as.character(z$id), "")) }, error = function(e) logical())
    kind <- function(m) if (m$src != "project") m$src else { ids <- strsplit(m$block %||% "", ",", fixed = TRUE)[[1]]; if (any(okmap[ids] %in% TRUE)) "project" else "wait" }
    kinds <- vapply(mv, kind, "")
    KL <- c(project = "From your project", evidence = "Helped by Evidence", you = "Only you", wait = "Waiting for data")
    n_of <- function(k) sum(kinds == k)
    mine <- which(kinds %in% c("you", "evidence"))
    div(class = "wr2-ol2",
      div(class = "wr2-story",
        div(class = "wr2-card", id = "wr_c_p1", wr_card_head(1, "The main message", "One sentence. It opens the Discussion and becomes the conclusion, so the paper says one thing."),
          tags$textarea(class = "wr2-msg", rows = 4, placeholder = "For example: in [population], [intervention] and [comparator] did not differ in [primary outcome], but the studies disagreed widely.", onchange = js("{msg:this.value, r:Math.random()}"), OL$msg)),
        div(class = "wr2-card", id = "wr_c_p2", wr_card_head(2, "Outcomes, in the order of the paper", "The primary outcome leads Methods, Results and the Discussion; the others follow in this order, each written the same way."),
          if (!length(OL$order)) div(class = "wr2-empty", "Define the outcomes in Data collection first.") else lapply(seq_along(OL$order), function(i) orow(OL$order[i], i)),
          div(class = "wr2-rolehelp",
            div(tags$b("Primary"), span("The main result of the paper: it comes first in Methods, Results, the Discussion and the abstract, and the conclusion is written from it. Only one.")),
            div(tags$b("Secondary"), span("Reported after the primary, one paragraph each, in the order of this list.")),
            div(tags$b("Not reported"), span("Kept in your project but left out of the paper.")))),
        div(class = "wr2-card", id = "wr_c_p3", wr_card_head(3, "What else the paper reports", "Each one adds its part to Methods and Results."),
          ck("rob", "Risk of bias of the studies", "Risk of bias"), ck("sens", "Sensitivity analysis (leave-one-out)", "Analysis"), ck("sub", "Subgroups and meta-regression", "Analysis"),
          ck("pb", "Publication bias", "Analysis"), ck("grade", "Certainty of the evidence (GRADE)", "GRADE"),
          div(class = "wr2-jnext", tags$button(type = "button", class = "wr2-pill pri", onclick = "wrSub('outline','paper')", HTML("Next: The paper &rarr;"))))),
      div(class = "wr2-paperv",
        div(class = "wr2-card wr2-glance", id = "wr_c_p4",
          wr_card_head(4, "Your paper at a glance", sprintf("%d parts, one square each, in the order of the PRISMA statement. The color says who writes it. Click a line to write that section.", length(mv)),
            tags$button(type = "button", class = "wr2-pill pri", onclick = "wrBuild(true)", HTML("Draft the paper from my project &rarr;"))),
          div(class = "wr2-gleg", lapply(names(KL), function(k) span(class = paste("lg", k), tags$i(), KL[[k]], tags$b(n_of(k))))),
          lapply(names(secs), function(sc) { ii <- which(vapply(mv, function(m) m$sec == sc, TRUE)); if (!length(ii)) return(NULL)
            tags$button(type = "button", class = "wr2-glrow", onclick = sprintf("wrJump('%s')", sc), title = paste("Write the", secs[[sc]]),
              span(class = "s", secs[[sc]]), span(class = "sq", lapply(ii, function(i) tags$i(class = kinds[i], title = paste0(mv[[i]]$title, ": ", KL[[kinds[i]]])))), span(class = "n", length(ii))) }),
          p(class = "wr2-h wr2-glnote", "Drafting adds what is missing and never removes your text.")),
        div(class = "wr2-card wr2-mine", id = "wr_c_p5",
          wr_card_head(5, sprintf("The parts only you can write (%d)", length(mine)), "They need your reading of the field. Everything else is drafted from your data and you only check it. Click one to write it.",
            tags$button(type = "button", class = "wr2-pill", onclick = "wrAllParts()", sprintf("See all %d parts", length(mv)))),
          if (!length(mine)) div(class = "wr2-empty", "None in this plan.") else lapply(mine, function(i) { m <- mv[[i]]
            tags$button(type = "button", class = "wr2-mn", onclick = sprintf("wrJump('%s')", m$sec),
              span(class = paste("dot", kinds[i])), span(class = "t", tags$b(m$title), tags$small(m$say)),
              span(class = "w", secs[[m$sec]] %||% "", if (kinds[i] == "evidence") tags$small("Evidence can help"))) })),
        tags$details(class = "wr2-card wr2-skel", id = "wr_allparts",
          tags$summary(tags$b("Every part, with its PRISMA item"), span(sprintf("%d parts in %d sections", length(mv), length(unique(vapply(mv, `[[`, "", "sec")))))),
          lapply(names(secs), function(sc) { z <- Filter(function(m) m$sec == sc, mv); if (!length(z)) return(NULL)
            tagList(div(class = "wr2-sksec", secs[[sc]]), lapply(seq_along(z), function(i) { m <- z[[i]]
              div(class = "wr2-mv", span(class = "k", i), span(class = "t", tags$b(m$title, if (nzchar(m$prisma %||% "")) span(class = "pr", paste("PRISMA", m$prisma))), tags$small(m$say)), span(class = paste("src", m$src), srcl[[m$src]])) })) }))))
  })

  # ---- the moves go to the page: the plan panel, the counts of the Paper card and "Build the page" read them
  observe({ req(in_write(), sent_ver() >= 0L); F <- tryCatch(facts(), error = function(e) NULL); req(F)
    mv <- wr_moves(F); st <- supp_state(); labs <- wr_supp_labels(wr_supp_items(st$sel, st$own))
    session$sendCustomMessage("wr_moves", list(moves = unname(mv), chips = tryCatch(wr_chips(F), error = function(e) list()), queue = as.list(paste0("f_", st$queue)), supp = lapply(names(labs), function(k) list(id = k, label = labs[[k]], short = sub("^Supplementary ", "", labs[[k]]), title = (Filter(function(z) z$id == k, wr_supp_items(st$sel, st$own))[[1]])$title)), abs_heads = F$fmt$abs_heads))
  })

  # ---- "Send to Writing" from Analysis, Risk of bias and Screening: the figure goes into the manuscript the next time Writing opens
  SEND_TITLE <- c(forest = "Forest plot", loo = "Leave-one-out plot", funnel = "Funnel plot", sg = "Subgroup analysis", mr = "Meta-regression", baujat = "Baujat plot", radial = "Galbraith plot", infl = "Influence diagnostics", rob = "Risk-of-bias figure", prisma = "PRISMA flow chart")
  observeEvent(input$wr_send, {
    k <- as.character(input$wr_send$k %||% ""); if (!k %in% names(SEND_TITLE)) return()
    st <- supp_state(); q <- st$queue; id <- NULL
    r <- tryCatch(ctx$raw(), error = function(e) NULL); oid <- if (!is.null(r$oid)) as.character(r$oid) else NA_character_
    oc <- S$outcomes; onm <- if (!is.na(oid)) as.character(oc$name[match(oid, as.character(oc$oid))]) else ""
    if (k %in% c("rob", "prisma")) id <- k
    else if (k %in% c("forest", "loo", "funnel") && !is.na(oid) && oid %in% as.character(oc$oid)) { pk <- wr_primary(isolate(outline())); id <- if (identical(oid, pk)) k else paste0(k, "_", oid) }
    else {
      z <- figs[[k]]; if (is.null(z) || !isTRUE(tryCatch(z$ok(), error = function(e) FALSE))) { showNotification("This figure is not ready yet.", type = "warning"); return() }
      p <- tempfile(fileext = ".png"); on.exit(unlink(p), add = TRUE)
      ok <- tryCatch({ z$draw(p, 200); file.exists(p) }, error = function(e) FALSE); if (!ok) { showNotification("The figure could not be drawn.", type = "error"); return() }
      d <- wr_png_dim(p); sid <- paste0(k, "_", format(as.numeric(Sys.time()) * 1000, scientific = FALSE))
      sent <- st$sent; sent[[sid]] <- list(title = paste0(SEND_TITLE[[k]], if (nzchar(onm %||% "")) paste0(": ", onm) else ""), caption = paste0(tryCatch(z$caption(), error = function(e) ""), if (nzchar(onm %||% "")) paste0(" Outcome: ", onm, ".") else ""),
        data = paste0("data:image/png;base64,", gsub("[\r\n]", "", jsonlite::base64_enc(readBin(p, "raw", file.size(p))))), w = unname(d[["w"]]) / 200 * 96, h = unname(d[["h"]]) / 200 * 96, at = format(Sys.time(), "%d %b %Y %H:%M"))
      supp_set(sent = sent); id <- paste0("s_", sid)
    }
    supp_set(queue = unique(c(q, id)))
    showNotification(sprintf("Sent to Writing: %s%s. It goes into the figures of your manuscript when you open Writing.", SEND_TITLE[[k]], if (nzchar(onm %||% "") && k %in% c("forest", "loo", "funnel", "sg", "mr", "baujat", "radial", "infl")) paste0(" of ", onm) else ""), type = "message", duration = 6)
  })
  observeEvent(input$wr_queue_done, { done <- sub("^f_", "", as.character(unlist(input$wr_queue_done$ids))); supp_set(queue = setdiff(supp_state()$queue, done)) })

  # ---- authors: the people you work with are saved in your account (for every review); this paper keeps its own copy, in order
  au_file <- function() sub("_writing_templates\\.tpl$", "_writing_people.tpl", tpl_file())
  people <- reactiveVal(NULL)
  people_load <- function() { f <- au_file(); x <- if (file.exists(f)) tryCatch(jsonlite::fromJSON(paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n"), simplifyVector = FALSE), error = function(e) list()) else list(); people(x); x }
  people_save <- function(x) { people(x); writeLines(as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", pretty = TRUE)), au_file(), useBytes = TRUE) }
  au_state <- reactive({ a <- wrs_all()$authors %||% list(); list(order = as.character(unlist(a$order)), corr = as.character(a$corr %||% ""), snap = a$snap %||% list()) })
  au_set <- function(order = NULL, corr = NULL, snap = NULL) {
    s <- tryCatch(jsonlite::fromJSON(isolate(S$wrs) %||% "", simplifyVector = FALSE), error = function(e) list()); a <- s$authors %||% list()
    if (!is.null(order)) a$order <- as.list(order); if (!is.null(corr)) a$corr <- corr; if (!is.null(snap)) a$snap <- snap
    s$authors <- a; S$wrs <- as.character(jsonlite::toJSON(s, auto_unbox = TRUE, null = "null"))
  }
  paper_authors <- reactive({ a <- au_state(); lapply(a$order, function(id) { p <- a$snap[[id]] %||% list(); p$corr <- identical(id, a$corr) || (!nzchar(a$corr) && identical(id, a$order[1])); p$id <- id; p }) -> L; Filter(function(z) nzchar(z$name %||% ""), L) })
  au_edit <- reactiveVal(NULL)   # the person being edited: an id, "new", or NULL
  # the saved people are read once, when Writing opens (not inside the panel, which would redraw it while it draws)
  observeEvent(in_write(), if (in_write() && is.null(people())) people_load())
  observeEvent(input$wr_au, { x <- input$wr_au; act <- x$act %||% ""; a <- au_state(); P <- people() %||% people_load()
    if (act == "add") { id <- x$id; if (is.null(P[[id]])) return(); sn <- a$snap; sn[[id]] <- P[[id]]; au_set(order = unique(c(a$order, id)), snap = sn) }
    if (act == "rm") au_set(order = setdiff(a$order, x$id), corr = if (identical(a$corr, x$id)) "" else a$corr)
    if (act == "mv") { i <- match(x$id, a$order); j <- i + as.integer(x$d); if (!is.na(i) && j >= 1 && j <= length(a$order)) { o <- a$order; o[c(i, j)] <- o[c(j, i)]; au_set(order = o) } }
    if (act == "corr") au_set(corr = x$id)
    if (act == "edit") au_edit(x$id)
    if (act == "new") au_edit("new")
    if (act == "cancel") au_edit(NULL)
    if (act == "save") { v <- x$v %||% list(); if (!nzchar(trimws(v$name %||% ""))) { showNotification("Write the name first.", type = "warning"); return() }
      id <- if (!is.null(x$id) && nzchar(x$id) && x$id != "new") x$id else paste0("p", format(as.numeric(Sys.time()) * 1000, scientific = FALSE))
      rec <- lapply(names(WR_AU_FIELDS), function(k) substr(trimws(as.character(v[[k]] %||% "")), 1, 300)); names(rec) <- names(WR_AU_FIELDS)
      P[[id]] <- rec; people_save(P); sn <- a$snap; if (id %in% a$order || isTRUE(x$add)) sn[[id]] <- rec
      au_set(order = if (isTRUE(x$add)) unique(c(a$order, id)) else a$order, snap = sn); au_edit(NULL)
      showNotification(sprintf("%s saved. You can add this person to any review.", rec$name), type = "message") }
    if (act == "forget") { P[[x$id]] <- NULL; people_save(P); au_edit(NULL) }
  })
  output$wr_authors_ui <- renderUI({
    req(in_write()); P <- people() %||% list(); a <- au_state(); ed <- au_edit(); A <- paper_authors()
    js <- function(obj) sprintf("Shiny.setInputValue('wr_au', %s, {priority:'event'})", obj)
    aff <- function(p) { x <- wr_aff_of(p); if (nzchar(x)) x else "No affiliation yet" }
    form <- function(id) { p <- if (!is.null(id) && id != "new") P[[id]] %||% list() else list()
      div(class = "wr2-auform", `data-id` = id %||% "new", tags$b(if (identical(id, "new")) "New person" else "Edit"),
        lapply(names(WR_AU_FIELDS), function(k) tags$label(class = "wr2-fl", span(WR_AU_FIELDS[[k]]), tags$input(type = if (k == "email") "email" else "text", `data-auf` = k, value = p[[k]] %||% ""))),
        div(class = "wr2-aubtns",
          tags$button(type = "button", class = "wr2-pill pri", onclick = sprintf("wrAuSave('%s', %s)", id, if (identical(id, "new")) "true" else "false"), if (identical(id, "new")) "Save and add to this paper" else "Save"),
          tags$button(type = "button", class = "wr2-pill", onclick = js("{act:'cancel', r:Math.random()}"), "Cancel"),
          if (!identical(id, "new")) tags$button(type = "button", class = "wr2-pill red", onclick = sprintf("if(confirm('Remove this person from your saved people? Papers that already list them keep them.'))%s", js(sprintf("{act:'forget', id:'%s', r:Math.random()}", id))), "Forget"))) }
    tagList(
      div(class = "wr3-grp", "On this paper", tags$small(if (length(A)) "★ corresponding author" else "")),
      if (!length(A)) div(class = "wr2-empty", "No authors yet. Add people you saved below, or a new person.") else lapply(seq_along(A), function(i) { p <- A[[i]]
        div(class = "wr2-au on",
          span(class = "mv", tags$button(type = "button", onclick = js(sprintf("{act:'mv', id:'%s', d:-1, r:Math.random()}", p$id)), HTML("&#9650;")), tags$button(type = "button", onclick = js(sprintf("{act:'mv', id:'%s', d:1, r:Math.random()}", p$id)), HTML("&#9660;"))),
          span(class = "n", i), span(class = "t", tags$b(paste0(p$name, if (nzchar(p$degrees %||% "")) paste0(", ", p$degrees) else "")), tags$small(aff(p))),
          tags$button(type = "button", class = paste("star", if (isTRUE(p$corr)) "on"), title = "Corresponding author", onclick = js(sprintf("{act:'corr', id:'%s', r:Math.random()}", p$id)), HTML("&#9733;")),
          tags$button(type = "button", class = "x", title = "Take off this paper", onclick = js(sprintf("{act:'rm', id:'%s', r:Math.random()}", p$id)), HTML("&times;"))) }),
      if (length(A)) tags$button(type = "button", class = "wr2-pill pri wide", onclick = "wrInsert('t_auth')", "Put on the title page"),
      div(class = "wr3-grp", "Add someone", tags$small(if (length(P)) sprintf("%d saved", length(P)) else "")),
      if (length(P) > 3) tags$input(type = "search", class = "wr3-ausearch", placeholder = "Search your saved people…"),
      if (identical(ed, "new")) form("new") else tags$button(type = "button", class = "wr2-pill wide", onclick = js("{act:'new', r:Math.random()}"), "+ New person"),
      if (!length(P)) div(class = "wr2-empty", style = "margin-top:8px", "People you save here are kept in your account, for all your reviews.")
      else lapply(names(P), function(id) { p <- P[[id]]; on <- id %in% a$order
        if (identical(ed, id)) return(form(id))
        div(class = "wr2-au saved",
          span(class = "t", tags$b(paste0(p$name, if (nzchar(p$degrees %||% "")) paste0(", ", p$degrees) else "")), tags$small(paste(c(p$position %||% "", aff(p))[nzchar(c(p$position %||% "", aff(p)))], collapse = " · "))),
          tags$button(type = "button", class = "ed", title = "Edit", onclick = js(sprintf("{act:'edit', id:'%s', r:Math.random()}", id)), HTML("&#9998;")),
          if (on) span(class = "in", "On the paper") else tags$button(type = "button", class = "wr2-pill", onclick = js(sprintf("{act:'add', id:'%s', r:Math.random()}", id)), "Add")) }))
  })
  outputOptions(output, "wr_authors_ui", suspendWhenHidden = FALSE)

  # ---- journal templates: the built-in ones and the ones you saved (kept in your account, for every review)
  tpl_file <- function() { u <- tryCatch(ctx$user(), error = function(e) NULL); em <- gsub("^-|-$", "", gsub("[^a-z0-9]+", "-", tolower(u$email %||% ""))); if (!nzchar(em)) em <- "user"
    d <- file.path(getwd(), "projects", em); dir.create(d, recursive = TRUE, showWarnings = FALSE); file.path(d, "_writing_templates.tpl") }
  tpls <- reactiveVal(NULL)
  tpl_load <- function() { f <- tpl_file(); x <- if (file.exists(f)) tryCatch(jsonlite::fromJSON(paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n"), simplifyVector = FALSE), error = function(e) list()) else list(); tpls(x); x }
  all_presets <- function() { u <- tpls() %||% tpl_load(); mine <- if (length(u)) stats::setNames(lapply(names(u), function(k) c(u[[k]], list(label = k, mine = TRUE))), paste0("u:", names(u))) else list(); c(WR_PRESETS[setdiff(names(WR_PRESETS), "custom")], mine) }
  observeEvent(input$wr_tpl_save, { x <- input$wr_tpl_save; nm <- substr(trimws(as.character(x$name %||% "")), 1, 60); if (!nzchar(nm)) return()
    u <- tpls() %||% tpl_load(); f <- x$fmt %||% list(); f$preset <- NULL; f$label <- NULL; u[[nm]] <- f; tpls(u)
    writeLines(as.character(jsonlite::toJSON(u, auto_unbox = TRUE, null = "null", pretty = TRUE)), tpl_file(), useBytes = TRUE)
    session$sendCustomMessage("wr_presets", list(presets = all_presets(), pick = paste0("u:", nm))); showNotification(sprintf("Template “%s” saved. It is available in all your reviews.", nm), type = "message") })
  observeEvent(input$wr_tpl_del, { nm <- sub("^u:", "", as.character(input$wr_tpl_del$k %||% "")); u <- tpls() %||% tpl_load(); u[[nm]] <- NULL; tpls(u)
    writeLines(as.character(jsonlite::toJSON(u, auto_unbox = TRUE, null = "null", pretty = TRUE)), tpl_file(), useBytes = TRUE)
    session$sendCustomMessage("wr_presets", list(presets = all_presets())) })
  output$wr_tpls <- renderUI({ req(in_write()); ps <- all_presets()
    div(class = "wr2-tpl", lapply(names(ps), function(k) { z <- ps[[k]]
      tags$button(type = "button", class = paste("t", if (isTRUE(z$mine)) "mine"), `data-tpl` = k, onclick = sprintf("wrTpl('%s')", k), span(z$label %||% k), tags$small(if (isTRUE(z$mine)) "Saved by you" else "Built in"),
        if (isTRUE(z$mine)) span(class = "del", title = "Delete this template", onclick = sprintf("event.stopPropagation();if(confirm('Delete this template?'))Shiny.setInputValue('wr_tpl_del', {k:'%s', r:Math.random()}, {priority:'event'})", k), HTML("&times;"))) }),
      tags$button(type = "button", class = "t add", onclick = "wrTplSave()", "+ Save these settings as a template")) })

  # ---- the check
  findings <- reactiveVal(NULL); ai_findings <- reactiveVal(NULL)
  observeEvent(input$wr_check, {
    D <- input$wr_check$D; req(D); F <- tryCatch(facts(), error = function(e) NULL)
    if (is.null(F)) { showNotification("Open the Write step once so the manuscript is ready to check.", type = "warning"); return() }
    d <- list(sec = D$sec, blocks = lapply(D$blocks %||% list(), function(b) list(id = b$id, sec = b$sec, title = b$title, stale = isTRUE(b$stale))), empty = as.character(unlist(D$empty)), titles = D$titles, words = lapply(D$words, function(z) suppressWarnings(as.numeric(z))),
              placeholders = as.integer(D$placeholders %||% 0), n_fig = as.integer(D$n_fig %||% 0), n_tab = as.integer(D$n_tab %||% 0), has_prisma_fig = isTRUE(D$has_prisma_fig), fmt = D$fmt)
    d$n_refs <- as.integer(D$n_refs %||% 0)
    f <- c(wr_check(F, d), wr_check_story(F, d)); if (length(f)) { key <- vapply(f, function(z) paste(z$level, z$text), ""); f <- f[!duplicated(key)]; lv <- c(error = 1, warn = 2, tip = 3); f <- f[order(vapply(f, function(z) lv[[z$level]], 0))] }
    findings(f); ai_findings(NULL); manu(D); checked_at(Sys.time())
  })
  manu <- reactiveVal(NULL); checked_at <- reactiveVal(NULL)
  output$wr_chk_top <- renderUI({ f <- findings(); n <- length(f %||% list()); cnt <- function(l) sum(vapply(f %||% list(), function(z) identical(z$level, l), TRUE))
    div(class = "wr2-restop", span(class = "wr2-cap", "BEFORE YOU SUBMIT"), div(class = "big", if (is.null(f)) "Not checked" else if (!n) "All clear" else sprintf("%d %s", n, if (n == 1) "note" else "notes")),
      if (!is.null(f) && n) div(class = "chips", span(sprintf("%d to fix", cnt("error"))), span(sprintf("%d to look at", cnt("warn"))), span(sprintf("%d %s", cnt("tip"), if (cnt("tip") == 1) "tip" else "tips")))) })
  observe({ t <- checked_at(); req(t); session$sendCustomMessage("wr_checked", list(t = format(t, "%H:%M"))) })
  output$wr_findings <- renderUI({
    f <- findings(); a <- ai_findings()
    if (is.null(f)) return(div(class = "wr-find-empty", "Nothing checked yet."))
    gol <- c(title = "Go to the title page", abstract = "Go to the Abstract", intro = "Go to the Introduction", methods = "Go to the Methods", results = "Go to the Results", discussion = "Go to the Discussion", conclusions = "Go to the Conclusions", refs = "Go to the references", tables = "Go to the tables", figures = "Go to the figures")
    row <- function(z, ai = FALSE) div(class = paste("wr2-sug", z$level), span(class = "ic", c(error = "!", warn = "?", tip = "i")[[z$level]]), span(class = "t", z$text, if (ai) tags$small("Second opinion from AI")),
      if (nzchar(z$where %||% "")) tags$button(type = "button", class = "wr2-pill", onclick = sprintf("wrJump('%s')", z$where), gol[[z$where]] %||% "Go there"))
    tagList(
      if (!length(f)) div(class = "wr-find-ok", tags$b("No problems found"), span("Everything the check can compare agrees with your project.")) else div(class = "wr-find-n", sprintf("%d %s", length(f), if (length(f) == 1) "thing to look at" else "things to look at")),
      lapply(f, row),
      if (!is.null(a)) tagList(tags$h4("Second opinion from AI"), if (!length(a)) div(class = "wr-find-ok", span("The AI found nothing more to add.")) else lapply(a, row, ai = TRUE),
        div(class = "aside", "The AI read your text and the facts of your project. It can be wrong: check each point yourself.")))
  })
  output$wr_ai_btn <- renderUI({
    if (is.null(ai)) return(NULL)
    tags$button(type = "button", class = "wr2-pill ai-look", onclick = "wrCheck(true)", "Ask the AI to read it")
  })
  observeEvent(input$wr_check, {
    if (!isTRUE(input$wr_check$ai) || is.null(ai)) return()
    if (!ai$ready()) { showNotification(ai$reason(), type = "warning", duration = 8); return() }
    D <- input$wr_check$D; F <- facts(); P <- F$pool
    facts_txt <- paste(c(sprintf("Studies included in the review: %s; in the meta-analysis: %s.", F$cn$ft[["include"]], F$cn$ma_n), sprintf("Records identified: %s; duplicates removed: %s.", F$cn$identified, F$cn$removed),
      if (!is.null(P)) sprintf("Pooled %s %s (95%% CI %s to %s), %s, I2 %s%%, tau2 %s, k = %d, model %s.", P$sm, wr_f(P$est), wr_f(P$lo), wr_f(P$hi), wr_p(P$p), wr_f(P$i2, 0), wr_f(P$tau2, 3), P$k, if (P$rand) "random-effects" else "common-effect") else "No pooled analysis available.",
      sprintf("Reviewers: %d. Registration: %s.", F$n_rev, if (nzchar(F$prospero)) F$prospero else "none")), collapse = "\n")
    doc <- paste(vapply(names(D$sec), function(n) sprintf("## %s\n%s", D$titles[[n]] %||% n, substr(as.character(D$sec[[n]]), 1, 6000)), ""), collapse = "\n\n")
    withProgress(message = "Reading your manuscript…", value = 0.5, {
      res <- ai_call(ai$key(), ai$model(), "You are a careful methodologist who reviews systematic reviews and meta-analyses before submission. Compare the manuscript with the project facts. Report only real problems: numbers that disagree with the facts, claims the data do not support, methods missing from the Methods that appear in the Results, statistical misreadings (for example calling I2 low when it is not, or reading a non-significant result as proof of no effect), and reporting gaps against PRISMA. Never invent facts. Each finding is one sentence. Say in 'where' which section it concerns (title, abstract, intro, methods, results, discussion, conclusions, refs, tables, figures). Return at most 8 findings, most serious first, or none.",
        list(ai_text_block(paste0("PROJECT FACTS\n", facts_txt, "\n\nMANUSCRIPT\n", doc))),
        list(type = "object", additionalProperties = FALSE, required = list("findings"), properties = list(findings = list(type = "array", items = list(type = "object", additionalProperties = FALSE, required = list("level", "where", "text"),
          properties = list(level = list(type = "string", enum = list("error", "warn", "tip")), where = list(type = "string"), text = list(type = "string")))))), max_tokens = 3000, effort = "medium", transport = getOption("ponderis.ai_transport", ai_http_transport))
    })
    if (!isTRUE(res$ok)) { showNotification(res$message, type = "error", duration = 10); return() }
    ai$record_usage(res$usage, ai$model())
    fl <- lapply(res$data$findings %||% list(), function(z) list(level = z$level %||% "warn", where = if ((z$where %||% "") %in% WR_SECTION_IDS) z$where else "", text = as.character(z$text %||% "")))
    ai_findings(Filter(function(z) nzchar(z$text), fl))
  }, priority = -1)

  # ---- Word and PDF
  observeEvent(input$wr_export, { x <- input$wr_export; exp(x); session$sendCustomMessage("wr_dl", list(id = if (identical(x$kind, "supp")) "wr_dl_supp" else "wr_dl_main")) })
  dl <- function(kind) function(file) {
    x <- exp(); req(x, identical(x$kind, kind))
    fmt <- x$fmt; fmt$numbered <- isTRUE(fmt$numbered) && kind == "main"; if (kind == "supp") { fmt$lines <- FALSE }
    wr_docx(file, x$blocks, fmt, title = x$title %||% "Manuscript", footer_text = "")
  }
  output$wr_dl_main <- downloadHandler(function() paste0(gsub("[^A-Za-z0-9]+", "-", S$name %||% "manuscript"), "-manuscript-", format(Sys.Date(), "%Y-%m-%d"), ".docx"), dl("main"), contentType = "application/vnd.openxmlformats-officedocument.wordprocessingml.document")
  output$wr_dl_supp <- downloadHandler(function() paste0(gsub("[^A-Za-z0-9]+", "-", S$name %||% "manuscript"), "-supplement-", format(Sys.Date(), "%Y-%m-%d"), ".docx"), dl("supp"), contentType = "application/vnd.openxmlformats-officedocument.wordprocessingml.document")
  for (o in c("wr_dl_main", "wr_dl_supp", "wr_dl_files", "wr_findings", "wr_ai_btn", "wr_supp_pick", "wr_supp_ui", "wr_supp_edit", "wr_outline_ui", "wr_tpls", "wr_chk_top")) outputOptions(output, o, suspendWhenHidden = FALSE)

  invisible(api)
}

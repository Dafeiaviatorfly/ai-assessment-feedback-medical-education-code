input_dir <- "data"
output_dir <- "outputs"
table_dir <- file.path(output_dir, "tables")
figure_dir <- file.path(output_dir, "figures")

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(table_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(figure_dir, recursive = TRUE, showWarnings = FALSE)

input_path <- function(x) file.path(input_dir, x)
input_exists <- function(x) file.exists(input_path(x))

read_table <- function(x) {
  utils::read.csv(input_path(x), stringsAsFactors = FALSE, check.names = FALSE)
}

write_table <- function(x, name) {
  utils::write.csv(x, file.path(table_dir, name), row.names = FALSE, na = "")
}

has_package <- function(x) {
  requireNamespace(x, quietly = TRUE)
}

need_packages <- function(x) {
  missing <- x[!vapply(x, has_package, logical(1))]
  if (length(missing) > 0) {
    stop("Missing packages: ", paste(missing, collapse = ", "))
  }
}

num <- function(x) suppressWarnings(as.numeric(x))
chr <- function(x) as.character(x)

pick_col <- function(data, candidates, required = TRUE) {
  hit <- candidates[candidates %in% names(data)]
  if (length(hit) == 0) {
    if (required) stop("Missing column: ", paste(candidates, collapse = " or "))
    return(NULL)
  }
  hit[1]
}

standard_percent <- function(x) {
  x <- num(x)
  ifelse(!is.na(x) & x <= 1, x * 100, x)
}

percent_label <- function(x) {
  x <- num(x)
  ifelse(abs(x - round(x)) < 0.05, paste0(round(x), "%"), sprintf("%.1f%%", x))
}

clean_label <- function(x) {
  x <- chr(x)
  x <- gsub("_", " ", x)
  x <- gsub("\\s*/\\s*", " or ", x)
  x <- gsub("\\s+", " ", x)
  trimws(x)
}

sentence_label <- function(x) {
  x <- clean_label(x)
  x <- tolower(x)
  x <- paste0(toupper(substr(x, 1, 1)), substr(x, 2, nchar(x)))
  x <- gsub("\\bai\\b", "AI", x, ignore.case = TRUE)
  x <- gsub("\\bgenai\\b", "GenAI", x, ignore.case = TRUE)
  x <- gsub("\\busmle\\b", "USMLE", x, ignore.case = TRUE)
  x <- gsub("\\bosce\\b", "OSCE", x, ignore.case = TRUE)
  x <- gsub("\\bgpt\\b", "GPT", x, ignore.case = TRUE)
  x <- gsub("\\bchatgpt\\b", "ChatGPT", x, ignore.case = TRUE)
  x
}

domain_levels <- c(
  "validity", "reliability", "fairness", "integrity",
  "transparency", "human_oversight", "implementation", "governance"
)

domain_labels <- c(
  validity = "Validity",
  reliability = "Reliability",
  fairness = "Fairness",
  integrity = "Integrity",
  transparency = "Transparency",
  human_oversight = "Human oversight",
  implementation = "Implementation",
  governance = "Governance"
)

domain_label <- function(x) {
  x <- chr(x)
  ifelse(x %in% names(domain_labels), unname(domain_labels[x]), sentence_label(x))
}

normalize_yes <- function(x) {
  x <- tolower(trimws(chr(x)))
  x %in% c("yes", "y", "true", "1", "present", "reported")
}

cohen_kappa <- function(a, b) {
  a <- chr(a)
  b <- chr(b)
  ok <- !(is.na(a) | is.na(b) | a == "" | b == "")
  a <- a[ok]
  b <- b[ok]
  if (length(a) == 0) return(NA_real_)
  levels_all <- sort(unique(c(a, b)))
  tab <- table(factor(a, levels = levels_all), factor(b, levels = levels_all))
  n <- sum(tab)
  po <- sum(diag(tab)) / n
  pe <- sum(rowSums(tab) * colSums(tab)) / (n * n)
  if (isTRUE(all.equal(1, pe))) return(NA_real_)
  (po - pe) / (1 - pe)
}

agreement_from_pairs <- function(data, variables = NULL, main_suffix = "_main", second_suffix = "_second") {
  if (is.null(variables)) {
    main_cols <- grep(paste0(main_suffix, "$"), names(data), value = TRUE)
    variables <- sub(paste0(main_suffix, "$"), "", main_cols)
  }

  out <- lapply(variables, function(v) {
    main_col <- paste0(v, main_suffix)
    second_col <- paste0(v, second_suffix)

    if (!(main_col %in% names(data)) || !(second_col %in% names(data))) return(NULL)

    a <- data[[main_col]]
    b <- data[[second_col]]
    ok <- !(is.na(a) | is.na(b) | chr(a) == "" | chr(b) == "")
    n <- sum(ok)
    agreement_n <- sum(chr(a[ok]) == chr(b[ok]))

    data.frame(
      variable = v,
      n = n,
      agreement_n = agreement_n,
      percent_agreement = ifelse(n > 0, 100 * agreement_n / n, NA_real_),
      cohen_kappa = cohen_kappa(a, b),
      stringsAsFactors = FALSE
    )
  })

  do.call(rbind, out)
}

make_base_theme <- function() {
  ggplot2::theme_minimal(base_family = "sans") +
    ggplot2::theme(
      plot.title = ggplot2::element_text(size = 16, face = "bold", hjust = 0, colour = "#222222"),
      axis.title = ggplot2::element_text(size = 12, face = "bold", colour = "#333333"),
      axis.text = ggplot2::element_text(size = 10.5, colour = "#333333"),
      legend.title = ggplot2::element_text(size = 11, colour = "#333333"),
      legend.text = ggplot2::element_text(size = 10, colour = "#333333"),
      panel.grid.major = ggplot2::element_line(colour = "#E5E5E5", linewidth = 0.35),
      panel.grid.minor = ggplot2::element_blank(),
      plot.background = ggplot2::element_rect(fill = "white", colour = NA),
      panel.background = ggplot2::element_rect(fill = "white", colour = NA)
    )
}

save_plot <- function(plot, name, width = 8, height = 8, dpi = 300) {
  ggplot2::ggsave(
    filename = file.path(figure_dir, paste0(name, ".png")),
    plot = plot,
    width = width,
    height = height,
    dpi = dpi,
    bg = "white"
  )
}

if (input_exists("annual_counts.csv")) {
  annual_counts_raw <- read_table("annual_counts.csv")
  year_col <- pick_col(annual_counts_raw, c("year_num", "year"))
  count_col <- pick_col(annual_counts_raw, c("n", "count", "records"))
  partial_col <- pick_col(annual_counts_raw, c("partial_year", "is_partial_year"), required = FALSE)

  annual_counts <- data.frame(
    year = as.integer(annual_counts_raw[[year_col]]),
    count = as.integer(annual_counts_raw[[count_col]]),
    stringsAsFactors = FALSE
  )

  annual_counts$year_type <- "Full year"

  if (!is.null(partial_col)) {
    annual_counts$year_type[grepl("true|partial|yes|1", tolower(chr(annual_counts_raw[[partial_col]])))] <- "Partial year"
  }

  annual_counts <- annual_counts[order(annual_counts$year), ]
  write_table(annual_counts, "annual_counts_summary.csv")
}

if (input_exists("fulltext_counts.csv")) {
  fulltext_raw <- read_table("fulltext_counts.csv")
  domain_col <- pick_col(fulltext_raw, c("domain"))
  yes_col <- pick_col(fulltext_raw, c("final_yes_n", "yes_n"))
  total_col <- pick_col(fulltext_raw, c("total_N", "total_n", "N", "n"))
  percent_col <- pick_col(fulltext_raw, c("final_yes_percent", "percent", "yes_percent"), required = FALSE)

  fulltext_counts <- data.frame(
    domain = chr(fulltext_raw[[domain_col]]),
    domain_label = domain_label(fulltext_raw[[domain_col]]),
    yes_n = num(fulltext_raw[[yes_col]]),
    total_n = num(fulltext_raw[[total_col]]),
    stringsAsFactors = FALSE
  )

  fulltext_counts$percent <- if (!is.null(percent_col)) {
    standard_percent(fulltext_raw[[percent_col]])
  } else {
    100 * fulltext_counts$yes_n / fulltext_counts$total_n
  }

  fulltext_counts <- fulltext_counts[order(match(fulltext_counts$domain, domain_levels)), ]
  write_table(fulltext_counts, "fulltext_reporting_domain_summary.csv")
}

if (input_exists("primary_vs_fulltext.csv")) {
  primary_raw <- read_table("primary_vs_fulltext.csv")
  domain_col <- pick_col(primary_raw, c("domain"))
  primary_col <- pick_col(primary_raw, c("primary_yes_n", "title_abstract_yes_n", "baseline_yes_n"))
  fulltext_col <- pick_col(primary_raw, c("fulltext_yes_n", "full_text_yes_n", "final_yes_n"))
  total_col <- pick_col(primary_raw, c("total_N", "total_n", "N", "n"))

  primary_vs_fulltext <- data.frame(
    domain = chr(primary_raw[[domain_col]]),
    domain_label = domain_label(primary_raw[[domain_col]]),
    primary_yes_n = num(primary_raw[[primary_col]]),
    fulltext_yes_n = num(primary_raw[[fulltext_col]]),
    total_n = num(primary_raw[[total_col]]),
    stringsAsFactors = FALSE
  )

  primary_vs_fulltext$primary_percent <- 100 * primary_vs_fulltext$primary_yes_n / primary_vs_fulltext$total_n
  primary_vs_fulltext$fulltext_percent <- 100 * primary_vs_fulltext$fulltext_yes_n / primary_vs_fulltext$total_n
  primary_vs_fulltext$net_yes_change <- primary_vs_fulltext$fulltext_yes_n - primary_vs_fulltext$primary_yes_n
  primary_vs_fulltext <- primary_vs_fulltext[order(match(primary_vs_fulltext$domain, domain_levels)), ]

  write_table(primary_vs_fulltext, "primary_vs_fulltext_reporting_shift.csv")
}

if (input_exists("fulltext_record_level.csv")) {
  fulltext_records <- read_table("fulltext_record_level.csv")
  present_domains <- intersect(domain_levels, names(fulltext_records))

  if (length(present_domains) > 0) {
    fulltext_from_records <- do.call(rbind, lapply(present_domains, function(d) {
      yes <- normalize_yes(fulltext_records[[d]])

      data.frame(
        domain = d,
        domain_label = domain_label(d),
        yes_n = sum(yes, na.rm = TRUE),
        total_n = length(yes),
        percent = 100 * sum(yes, na.rm = TRUE) / length(yes),
        stringsAsFactors = FALSE
      )
    }))

    write_table(fulltext_from_records, "fulltext_reporting_domain_summary_from_records.csv")
  }
}

if (input_exists("stage1_agreement.csv")) {
  stage1_raw <- read_table("stage1_agreement.csv")
  variable_col <- pick_col(stage1_raw, c("variable", "category"))
  n_col <- pick_col(stage1_raw, c("N", "n"))
  agreement_col <- pick_col(stage1_raw, c("agreement_n", "same_n"))
  kappa_col <- pick_col(stage1_raw, c("cohen_kappa", "kappa"), required = FALSE)

  stage1_agreement <- data.frame(
    variable = chr(stage1_raw[[variable_col]]),
    n = num(stage1_raw[[n_col]]),
    agreement_n = num(stage1_raw[[agreement_col]]),
    stringsAsFactors = FALSE
  )

  stage1_agreement$percent_agreement <- 100 * stage1_agreement$agreement_n / stage1_agreement$n
  stage1_agreement$cohen_kappa <- if (!is.null(kappa_col)) num(stage1_raw[[kappa_col]]) else NA_real_

  write_table(stage1_agreement, "stage1_agreement_summary.csv")
}

if (input_exists("stage2_agreement.csv")) {
  stage2_raw <- read_table("stage2_agreement.csv")
  variable_col <- pick_col(stage2_raw, c("variable", "domain"))
  n_col <- pick_col(stage2_raw, c("N", "n"))
  agreement_col <- pick_col(stage2_raw, c("agreement_n", "same_n"))
  kappa_col <- pick_col(stage2_raw, c("cohen_kappa", "kappa"), required = FALSE)

  stage2_agreement <- data.frame(
    variable = chr(stage2_raw[[variable_col]]),
    n = num(stage2_raw[[n_col]]),
    agreement_n = num(stage2_raw[[agreement_col]]),
    stringsAsFactors = FALSE
  )

  stage2_agreement$percent_agreement <- 100 * stage2_agreement$agreement_n / stage2_agreement$n
  stage2_agreement$cohen_kappa <- if (!is.null(kappa_col)) num(stage2_raw[[kappa_col]]) else NA_real_

  write_table(stage2_agreement, "stage2_agreement_summary.csv")
}

if (input_exists("stage1_pair_coding.csv")) {
  stage1_pairs <- read_table("stage1_pair_coding.csv")
  stage1_from_pairs <- agreement_from_pairs(stage1_pairs)

  if (!is.null(stage1_from_pairs) && nrow(stage1_from_pairs) > 0) {
    write_table(stage1_from_pairs, "stage1_agreement_summary_from_pairs.csv")
  }
}

if (input_exists("stage2_pair_coding.csv")) {
  stage2_pairs <- read_table("stage2_pair_coding.csv")
  stage2_from_pairs <- agreement_from_pairs(stage2_pairs)

  if (!is.null(stage2_from_pairs) && nrow(stage2_from_pairs) > 0) {
    write_table(stage2_from_pairs, "stage2_agreement_summary_from_pairs.csv")
  }
}

if (input_exists("partial_year_sensitivity.csv")) {
  partial_raw <- read_table("partial_year_sensitivity.csv")
  domain_col <- pick_col(partial_raw, c("domain"))
  all_yes_col <- pick_col(partial_raw, c("all_years_yes_n"))
  all_n_col <- pick_col(partial_raw, c("all_years_N", "all_years_n"))
  excl_yes_col <- pick_col(partial_raw, c("excluding_2026_yes_n"))
  excl_n_col <- pick_col(partial_raw, c("excluding_2026_N", "excluding_2026_n"))

  partial_year <- data.frame(
    domain = chr(partial_raw[[domain_col]]),
    domain_label = domain_label(partial_raw[[domain_col]]),
    all_years_yes_n = num(partial_raw[[all_yes_col]]),
    all_years_n = num(partial_raw[[all_n_col]]),
    excluding_2026_yes_n = num(partial_raw[[excl_yes_col]]),
    excluding_2026_n = num(partial_raw[[excl_n_col]]),
    stringsAsFactors = FALSE
  )

  partial_year$all_years_percent <- 100 * partial_year$all_years_yes_n / partial_year$all_years_n
  partial_year$excluding_2026_percent <- 100 * partial_year$excluding_2026_yes_n / partial_year$excluding_2026_n
  partial_year$percent_difference <- partial_year$all_years_percent - partial_year$excluding_2026_percent
  partial_year <- partial_year[order(match(partial_year$domain, domain_levels)), ]

  write_table(partial_year, "partial_year_sensitivity_summary.csv")
}

run_subgroup_from_records <- function(data, group_col, family_name) {
  present_domains <- intersect(domain_levels, names(data))

  if (!(group_col %in% names(data)) || length(present_domains) == 0) return(NULL)

  group_value <- normalize_yes(data[[group_col]])

  out <- do.call(rbind, lapply(present_domains, function(d) {
    domain_yes <- normalize_yes(data[[d]])
    tab <- table(factor(group_value, levels = c(TRUE, FALSE)), factor(domain_yes, levels = c(TRUE, FALSE)))

    group_a_n <- sum(group_value)
    group_b_n <- sum(!group_value)
    group_a_yes_n <- sum(group_value & domain_yes)
    group_b_yes_n <- sum(!group_value & domain_yes)
    p_value <- tryCatch(stats::fisher.test(tab)$p.value, error = function(e) NA_real_)

    data.frame(
      family = family_name,
      domain = d,
      domain_label = domain_label(d),
      group_a = paste0(group_col, ": yes"),
      group_a_yes_n = group_a_yes_n,
      group_a_n = group_a_n,
      group_a_percent = ifelse(group_a_n > 0, 100 * group_a_yes_n / group_a_n, NA_real_),
      group_b = paste0(group_col, ": no"),
      group_b_yes_n = group_b_yes_n,
      group_b_n = group_b_n,
      group_b_percent = ifelse(group_b_n > 0, 100 * group_b_yes_n / group_b_n, NA_real_),
      fisher_p = p_value,
      stringsAsFactors = FALSE
    )
  }))

  out$p_adjust_BH_within_family <- stats::p.adjust(out$fisher_p, method = "BH")
  out
}

if (input_exists("subgroup_tests.csv")) {
  subgroup_raw <- read_table("subgroup_tests.csv")

  family_col <- pick_col(subgroup_raw, c("family"))
  domain_col <- pick_col(subgroup_raw, c("domain"))
  ga_col <- pick_col(subgroup_raw, c("group_a"))
  gb_col <- pick_col(subgroup_raw, c("group_b"))
  ga_yes_col <- pick_col(subgroup_raw, c("group_a_yes_n"))
  ga_n_col <- pick_col(subgroup_raw, c("group_a_N", "group_a_n"))
  gb_yes_col <- pick_col(subgroup_raw, c("group_b_yes_n"))
  gb_n_col <- pick_col(subgroup_raw, c("group_b_N", "group_b_n"))
  fisher_col <- pick_col(subgroup_raw, c("fisher_p"), required = FALSE)
  padj_col <- pick_col(subgroup_raw, c("p_adjust_BH_within_family", "p_adjust_BH"), required = FALSE)

  subgroup_tests <- data.frame(
    family = chr(subgroup_raw[[family_col]]),
    domain = chr(subgroup_raw[[domain_col]]),
    domain_label = domain_label(subgroup_raw[[domain_col]]),
    group_a = chr(subgroup_raw[[ga_col]]),
    group_a_yes_n = num(subgroup_raw[[ga_yes_col]]),
    group_a_n = num(subgroup_raw[[ga_n_col]]),
    group_b = chr(subgroup_raw[[gb_col]]),
    group_b_yes_n = num(subgroup_raw[[gb_yes_col]]),
    group_b_n = num(subgroup_raw[[gb_n_col]]),
    stringsAsFactors = FALSE
  )

  subgroup_tests$group_a_percent <- 100 * subgroup_tests$group_a_yes_n / subgroup_tests$group_a_n
  subgroup_tests$group_b_percent <- 100 * subgroup_tests$group_b_yes_n / subgroup_tests$group_b_n
  subgroup_tests$fisher_p <- if (!is.null(fisher_col)) num(subgroup_raw[[fisher_col]]) else NA_real_
  subgroup_tests$p_adjust_BH_within_family <- if (!is.null(padj_col)) {
    num(subgroup_raw[[padj_col]])
  } else {
    ave(subgroup_tests$fisher_p, subgroup_tests$family, FUN = function(x) stats::p.adjust(x, method = "BH"))
  }

  write_table(subgroup_tests, "subgroup_tests_summary.csv")
}

if (input_exists("subgroup_record_level.csv")) {
  subgroup_records <- read_table("subgroup_record_level.csv")

  subgroup_from_records <- do.call(rbind, list(
    run_subgroup_from_records(subgroup_records, "generative_ai_related", "generative_vs_non_generative"),
    run_subgroup_from_records(subgroup_records, "post_chatgpt_period", "post_vs_pre_chatgpt"),
    run_subgroup_from_records(subgroup_records, "assessment_content_generation", "content_generation_vs_other")
  ))

  if (!is.null(subgroup_from_records) && nrow(subgroup_from_records) > 0) {
    write_table(subgroup_from_records, "subgroup_tests_summary_from_records.csv")
  }
}

plot_packages <- c("ggplot2", "scales")

if (exists("annual_counts") && all(vapply(plot_packages, has_package, logical(1)))) {
  base_theme <- make_base_theme()

  annual_plot <- annual_counts
  annual_plot$line_count <- ifelse(annual_plot$year_type == "Partial year", NA_real_, annual_plot$count)
  annual_plot$year_factor <- factor(annual_plot$year, levels = annual_plot$year)

  y_max <- max(200, ceiling(max(annual_plot$count, na.rm = TRUE) / 50) * 50)
  post_start <- ifelse(any(annual_plot$year == 2023), which(annual_plot$year == 2023) - 0.5, NA_real_)

  figure2 <- ggplot2::ggplot(annual_plot, ggplot2::aes(x = year_factor, y = count)) +
    {
      if (!is.na(post_start)) {
        ggplot2::annotate("rect", xmin = post_start, xmax = Inf, ymin = -Inf, ymax = Inf, fill = "#D9D9D9", alpha = 0.35)
      }
    } +
    ggplot2::geom_col(ggplot2::aes(fill = year_type), width = 0.72) +
    ggplot2::geom_line(ggplot2::aes(y = line_count, group = 1), linewidth = 1.1, colour = "#2F6699", na.rm = TRUE) +
    ggplot2::geom_point(ggplot2::aes(y = line_count), size = 2.2, colour = "#2F6699", na.rm = TRUE) +
    {
      if (!is.na(post_start)) {
        ggplot2::geom_vline(xintercept = post_start, colour = "#C85446", linewidth = 0.8, linetype = "dashed")
      }
    } +
    ggplot2::scale_fill_manual(values = c("Full year" = "#5B8DB8", "Partial year" = "#B8BEC8")) +
    ggplot2::scale_y_continuous(breaks = seq(0, y_max, 50), limits = c(0, y_max), expand = c(0, 0)) +
    ggplot2::labs(title = "Annual publication trend", x = NULL, y = "Publications", fill = NULL) +
    base_theme +
    ggplot2::theme(panel.grid.major.x = ggplot2::element_blank())

  save_plot(figure2, "Figure2_annual_publication_trend", width = 9, height = 5.5)
}

if (input_exists("figure3_journal_counts.csv") && input_exists("figure3_journal_profile.csv")) {
  need_packages(c("ggplot2", "scales", "patchwork", "ggrepel"))
  base_theme <- make_base_theme()

  journal_counts <- read_table("figure3_journal_counts.csv")
  journal_counts$journal <- chr(journal_counts$journal)
  journal_counts$records <- num(journal_counts$records)
  journal_counts <- journal_counts[order(journal_counts$records), ]
  journal_counts$journal <- factor(journal_counts$journal, levels = journal_counts$journal)

  journal_profile <- read_table("figure3_journal_profile.csv")
  journal_profile$journal <- chr(journal_profile$journal)
  journal_profile$records <- num(journal_profile$records)
  journal_profile$total_citations <- num(journal_profile$total_citations)
  journal_profile$mean_citations <- if ("mean_citations" %in% names(journal_profile)) {
    num(journal_profile$mean_citations)
  } else {
    journal_profile$total_citations / journal_profile$records
  }
  journal_profile$mean_year <- num(journal_profile$mean_year)
  journal_profile$log_records <- log10(journal_profile$records + 1)
  journal_profile$log_citations <- log10(journal_profile$total_citations + 1)
  journal_profile$label_flag <- if ("label" %in% names(journal_profile)) {
    normalize_yes(journal_profile$label)
  } else {
    journal_profile$records >= stats::quantile(journal_profile$records, 0.85, na.rm = TRUE) |
      journal_profile$total_citations >= stats::quantile(journal_profile$total_citations, 0.85, na.rm = TRUE)
  }

  write_table(journal_counts, "figure3_journal_counts_summary.csv")
  write_table(journal_profile, "figure3_journal_profile_summary.csv")

  figure3a <- ggplot2::ggplot(journal_counts, ggplot2::aes(x = records, y = journal)) +
    ggplot2::geom_col(fill = "#5B8DB8", width = 0.75) +
    ggplot2::labs(title = "A", x = "Records", y = NULL) +
    base_theme +
    ggplot2::theme(
      axis.text.y = ggplot2::element_text(face = "italic"),
      panel.grid.major.y = ggplot2::element_blank()
    )

  figure3b <- ggplot2::ggplot(journal_profile, ggplot2::aes(x = log_records, y = log_citations)) +
    ggplot2::geom_point(ggplot2::aes(size = mean_citations, colour = mean_year), alpha = 0.85) +
    ggrepel::geom_text_repel(
      data = journal_profile[journal_profile$label_flag, ],
      ggplot2::aes(label = journal),
      size = 3,
      fontface = "italic",
      max.overlaps = Inf,
      min.segment.length = 0
    ) +
    ggplot2::scale_colour_gradient(low = "#4C78A8", high = "#D6AD55", name = "Mean year") +
    ggplot2::scale_size_continuous(name = "Mean citations", range = c(1, 10)) +
    ggplot2::labs(title = "B", x = "log10(records + 1)", y = "log10(total citations + 1)") +
    base_theme

  figure3 <- figure3a / figure3b + patchwork::plot_layout(heights = c(0.85, 1.45))
  save_plot(figure3, "Figure3_journal_landscape", width = 8, height = 8)
}

if (
  input_exists("figure4_country_nodes.csv") &&
    input_exists("figure4_country_edges.csv") &&
    input_exists("figure4_institutions.csv") &&
    input_exists("figure4_authors.csv")
) {
  need_packages(c("ggplot2", "scales", "patchwork", "ggrepel", "igraph", "ggraph"))
  base_theme <- make_base_theme()

  country_nodes <- read_table("figure4_country_nodes.csv")
  country_edges <- read_table("figure4_country_edges.csv")
  country_nodes$country <- chr(country_nodes$country)
  country_nodes$records <- num(country_nodes$records)
  country_edges$from <- chr(country_edges$from)
  country_edges$to <- chr(country_edges$to)
  country_edges$weight <- num(country_edges$weight)

  graph_country <- igraph::graph_from_data_frame(
    country_edges,
    vertices = data.frame(name = country_nodes$country, country_nodes, stringsAsFactors = FALSE),
    directed = FALSE
  )

  if (all(c("x", "y") %in% names(country_nodes))) {
    layout_country <- data.frame(
      name = country_nodes$country,
      x = num(country_nodes$x),
      y = num(country_nodes$y),
      stringsAsFactors = FALSE
    )
  } else {
    layout_country <- as.data.frame(ggraph::create_layout(graph_country, layout = "fr"))[, c("name", "x", "y")]
  }

  country_edges_xy <- merge(country_edges, layout_country, by.x = "from", by.y = "name", all.x = TRUE)
  country_edges_xy <- merge(country_edges_xy, layout_country, by.x = "to", by.y = "name", all.x = TRUE, suffixes = c("", "end"))
  country_nodes_xy <- merge(country_nodes, layout_country, by.x = "country", by.y = "name", all.x = TRUE)

  figure4a <- ggplot2::ggplot() +
    ggplot2::geom_segment(
      data = country_edges_xy,
      ggplot2::aes(x = x, y = y, xend = xend, yend = yend, linewidth = weight),
      colour = "#BDBDBD",
      alpha = 0.55
    ) +
    ggplot2::geom_point(
      data = country_nodes_xy,
      ggplot2::aes(x = x, y = y, size = records),
      colour = "#5B8DB8",
      alpha = 0.95
    ) +
    ggrepel::geom_text_repel(
      data = country_nodes_xy,
      ggplot2::aes(x = x, y = y, label = country),
      size = 3.2,
      max.overlaps = Inf,
      min.segment.length = 0
    ) +
    ggplot2::scale_size_continuous(name = "Records", range = c(3, 12)) +
    ggplot2::scale_linewidth_continuous(range = c(0.2, 1.8), guide = "none") +
    ggplot2::labs(title = "A") +
    ggplot2::theme_void(base_family = "sans") +
    ggplot2::theme(plot.title = ggplot2::element_text(size = 16, face = "bold"))

  institutions <- read_table("figure4_institutions.csv")
  institutions$institution <- chr(institutions$institution)
  institutions$records <- num(institutions$records)
  institutions <- institutions[order(institutions$records), ]
  institutions$institution <- factor(institutions$institution, levels = institutions$institution)

  figure4b <- ggplot2::ggplot(institutions, ggplot2::aes(x = records, y = institution)) +
    ggplot2::geom_col(fill = "#78A878", width = 0.72) +
    ggplot2::labs(title = "B", x = "Records", y = NULL) +
    base_theme +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())

  authors <- read_table("figure4_authors.csv")
  authors$author <- chr(authors$author)
  authors$weighted_publications <- num(authors$weighted_publications)
  authors$weighted_citations <- num(authors$weighted_citations)
  authors$mean_year <- num(authors$mean_year)
  authors$records <- num(authors$records)
  authors$label_flag <- if ("label" %in% names(authors)) normalize_yes(authors$label) else TRUE

  figure4c <- ggplot2::ggplot(authors, ggplot2::aes(x = weighted_publications, y = weighted_citations)) +
    ggplot2::geom_point(ggplot2::aes(size = records, colour = mean_year), alpha = 0.88) +
    ggrepel::geom_text_repel(
      data = authors[authors$label_flag, ],
      ggplot2::aes(label = author),
      size = 3.4,
      max.overlaps = Inf,
      min.segment.length = 0
    ) +
    ggplot2::scale_colour_gradient(low = "#4C78A8", high = "#D6AD55", name = "Mean year") +
    ggplot2::scale_size_continuous(name = "Records", range = c(3, 11)) +
    ggplot2::labs(title = "C", x = "Weighted publications", y = "log10(weighted citations + 1)") +
    base_theme

  figure4 <- (figure4a + figure4b) / figure4c + patchwork::plot_layout(heights = c(1, 1.45))
  save_plot(figure4, "Figure4_collaboration_contributor_structure", width = 8, height = 8)
}

if (
  input_exists("figure5_keyword_nodes.csv") &&
    input_exists("figure5_keyword_edges.csv") &&
    input_exists("figure5_keyword_temporal.csv")
) {
  need_packages(c("ggplot2", "scales", "patchwork", "ggrepel", "igraph", "ggraph"))
  base_theme <- make_base_theme()

  keyword_nodes <- read_table("figure5_keyword_nodes.csv")
  keyword_edges <- read_table("figure5_keyword_edges.csv")
  keyword_nodes$keyword <- chr(keyword_nodes$keyword)
  keyword_nodes$frequency <- num(keyword_nodes$frequency)
  keyword_nodes$cluster <- as.factor(keyword_nodes$cluster)
  keyword_edges$from <- chr(keyword_edges$from)
  keyword_edges$to <- chr(keyword_edges$to)
  keyword_edges$weight <- num(keyword_edges$weight)

  graph_keyword <- igraph::graph_from_data_frame(
    keyword_edges,
    vertices = data.frame(name = keyword_nodes$keyword, keyword_nodes, stringsAsFactors = FALSE),
    directed = FALSE
  )

  if (all(c("x", "y") %in% names(keyword_nodes))) {
    layout_keyword <- data.frame(
      name = keyword_nodes$keyword,
      x = num(keyword_nodes$x),
      y = num(keyword_nodes$y),
      stringsAsFactors = FALSE
    )
  } else {
    layout_keyword <- as.data.frame(ggraph::create_layout(graph_keyword, layout = "fr"))[, c("name", "x", "y")]
  }

  keyword_edges_xy <- merge(keyword_edges, layout_keyword, by.x = "from", by.y = "name", all.x = TRUE)
  keyword_edges_xy <- merge(keyword_edges_xy, layout_keyword, by.x = "to", by.y = "name", all.x = TRUE, suffixes = c("", "end"))
  keyword_nodes_xy <- merge(keyword_nodes, layout_keyword, by.x = "keyword", by.y = "name", all.x = TRUE)

  figure5a <- ggplot2::ggplot() +
    ggplot2::geom_segment(
      data = keyword_edges_xy,
      ggplot2::aes(x = x, y = y, xend = xend, yend = yend, linewidth = weight),
      colour = "#D9D9D9",
      alpha = 0.5
    ) +
    ggplot2::geom_point(
      data = keyword_nodes_xy,
      ggplot2::aes(x = x, y = y, size = frequency, colour = cluster),
      alpha = 0.9
    ) +
    ggrepel::geom_text_repel(
      data = keyword_nodes_xy,
      ggplot2::aes(x = x, y = y, label = keyword),
      size = 3.1,
      max.overlaps = Inf,
      min.segment.length = 0
    ) +
    ggplot2::scale_size_continuous(name = "Frequency", range = c(3, 13)) +
    ggplot2::scale_linewidth_continuous(range = c(0.15, 1.1), guide = "none") +
    ggplot2::labs(title = "A", colour = "Cluster") +
    ggplot2::theme_void(base_family = "sans") +
    ggplot2::theme(plot.title = ggplot2::element_text(size = 16, face = "bold"), legend.position = "right")

  keyword_temporal <- read_table("figure5_keyword_temporal.csv")
  keyword_temporal$keyword <- chr(keyword_temporal$keyword)
  keyword_temporal$mean_year <- num(keyword_temporal$mean_year)
  keyword_temporal$frequency <- num(keyword_temporal$frequency)
  keyword_temporal$cluster <- as.factor(keyword_temporal$cluster)
  keyword_temporal <- keyword_temporal[order(keyword_temporal$mean_year), ]
  keyword_temporal$keyword <- factor(keyword_temporal$keyword, levels = keyword_temporal$keyword)

  figure5b <- ggplot2::ggplot(keyword_temporal, ggplot2::aes(x = mean_year, y = keyword)) +
    ggplot2::geom_segment(
      ggplot2::aes(x = min(mean_year, na.rm = TRUE), xend = mean_year, yend = keyword, colour = cluster),
      linewidth = 0.8,
      alpha = 0.55
    ) +
    ggplot2::geom_point(ggplot2::aes(size = frequency, colour = cluster), alpha = 0.9) +
    ggplot2::scale_x_continuous(breaks = scales::pretty_breaks()) +
    ggplot2::scale_size_continuous(name = "Frequency", range = c(3, 13)) +
    ggplot2::labs(title = "B", x = "Mean publication year", y = NULL, colour = "Cluster") +
    base_theme

  figure5 <- figure5a / figure5b + patchwork::plot_layout(heights = c(1, 1.25))
  save_plot(figure5, "Figure5_keyword_structure", width = 8, height = 8)
}

if (input_exists("figure6_ai_function_matrix.csv")) {
  need_packages(c("ggplot2", "scales"))
  base_theme <- make_base_theme()

  ai_function <- read_table("figure6_ai_function_matrix.csv")
  ai_function$ai_type <- sentence_label(ai_function$ai_type)
  ai_function$assessment_function <- sentence_label(ai_function$assessment_function)
  ai_function$count <- num(ai_function$count)

  write_table(ai_function, "figure6_ai_function_matrix_summary.csv")

  ai_order <- aggregate(count ~ ai_type, ai_function, sum, na.rm = TRUE)
  ai_order <- ai_order$ai_type[order(ai_order$count)]
  function_order <- aggregate(count ~ assessment_function, ai_function, sum, na.rm = TRUE)
  function_order <- function_order$assessment_function[order(-function_order$count)]

  ai_function$ai_type <- factor(ai_function$ai_type, levels = ai_order)
  ai_function$assessment_function <- factor(ai_function$assessment_function, levels = function_order)

  figure6a <- ggplot2::ggplot(ai_function, ggplot2::aes(x = assessment_function, y = ai_type, fill = count)) +
    ggplot2::geom_tile(colour = "white", linewidth = 0.7) +
    ggplot2::geom_text(ggplot2::aes(label = ifelse(count > 0, as.character(round(count)), "")), size = 3.3, colour = "#3F3F3F") +
    ggplot2::scale_fill_gradient(low = "#E7EDF5", high = "#336996", name = "Count") +
    ggplot2::labs(title = "A", x = NULL, y = NULL) +
    base_theme +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(angle = 45, hjust = 1, vjust = 1),
      panel.grid = ggplot2::element_blank()
    )
}

if (input_exists("figure6_setting_learner_matrix.csv")) {
  need_packages(c("ggplot2", "scales"))
  base_theme <- make_base_theme()

  setting_learner <- read_table("figure6_setting_learner_matrix.csv")
  setting_learner$assessment_setting <- sentence_label(setting_learner$assessment_setting)
  setting_learner$learner_stage <- sentence_label(setting_learner$learner_stage)
  setting_learner$count <- num(setting_learner$count)

  write_table(setting_learner, "figure6_setting_learner_matrix_summary.csv")

  setting_order <- aggregate(count ~ assessment_setting, setting_learner, sum, na.rm = TRUE)
  setting_order <- setting_order$assessment_setting[order(setting_order$count)]
  learner_order <- aggregate(count ~ learner_stage, setting_learner, sum, na.rm = TRUE)
  learner_order <- learner_order$learner_stage[order(-learner_order$count)]

  setting_learner$assessment_setting <- factor(setting_learner$assessment_setting, levels = setting_order)
  setting_learner$learner_stage <- factor(setting_learner$learner_stage, levels = learner_order)

  figure6b <- ggplot2::ggplot(setting_learner, ggplot2::aes(x = learner_stage, y = assessment_setting, fill = count)) +
    ggplot2::geom_tile(colour = "white", linewidth = 0.7) +
    ggplot2::geom_text(ggplot2::aes(label = ifelse(count > 0, as.character(round(count)), "")), size = 3.3, colour = "#3F3F3F") +
    ggplot2::scale_fill_gradient(low = "#E4EFE7", high = "#33814A", name = "Count") +
    ggplot2::labs(title = "B", x = NULL, y = NULL) +
    base_theme +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(angle = 45, hjust = 1, vjust = 1),
      panel.grid = ggplot2::element_blank()
    )
}

if (exists("figure6a") && exists("figure6b")) {
  need_packages(c("patchwork"))
  figure6 <- figure6a / figure6b + patchwork::plot_layout(heights = c(1, 1.18))
  save_plot(figure6, "Figure6_evidence_maps", width = 8, height = 8)
}

if (exists("fulltext_counts") && all(vapply(c("ggplot2", "scales"), has_package, logical(1)))) {
  base_theme <- make_base_theme()

  figure7a_data <- fulltext_counts[order(fulltext_counts$percent), ]
  figure7a_data$domain_label <- factor(figure7a_data$domain_label, levels = figure7a_data$domain_label)

  figure7a <- ggplot2::ggplot(figure7a_data, ggplot2::aes(x = percent, y = domain_label)) +
    ggplot2::geom_col(fill = "#5B8DB8", width = 0.68) +
    ggplot2::geom_text(ggplot2::aes(label = percent_label(percent)), hjust = -0.1, size = 4, colour = "#4D4D4D") +
    ggplot2::scale_x_continuous(breaks = c(0, 20, 40, 60, 70), limits = c(0, 70), expand = ggplot2::expansion(mult = c(0, 0.02))) +
    ggplot2::labs(title = "A", x = "Yes (%)", y = NULL) +
    base_theme +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
}

if (exists("subgroup_tests") && all(vapply(c("ggplot2", "scales"), has_package, logical(1)))) {
  base_theme <- make_base_theme()

  families <- unique(subgroup_tests$family)
  post_family <- families[grepl("post", families, ignore.case = TRUE) & grepl("chatgpt|pre", families, ignore.case = TRUE)]
  gen_family <- families[grepl("generative", families, ignore.case = TRUE)]

  subgroup_reporting <- data.frame()

  if (length(post_family) > 0) {
    tmp <- subgroup_tests[subgroup_tests$family == post_family[1], ]

    subgroup_reporting <- rbind(
      subgroup_reporting,
      data.frame(
        subgroup = "Post-ChatGPT: Yes",
        domain = tmp$domain,
        domain_label = tmp$domain_label,
        percent = tmp$group_a_percent,
        stringsAsFactors = FALSE
      ),
      data.frame(
        subgroup = "Post-ChatGPT: No",
        domain = tmp$domain,
        domain_label = tmp$domain_label,
        percent = tmp$group_b_percent,
        stringsAsFactors = FALSE
      )
    )
  }

  if (length(gen_family) > 0) {
    tmp <- subgroup_tests[subgroup_tests$family == gen_family[1], ]

    subgroup_reporting <- rbind(
      subgroup_reporting,
      data.frame(
        subgroup = "Generative AI: Yes",
        domain = tmp$domain,
        domain_label = tmp$domain_label,
        percent = tmp$group_a_percent,
        stringsAsFactors = FALSE
      ),
      data.frame(
        subgroup = "Generative AI: No",
        domain = tmp$domain,
        domain_label = tmp$domain_label,
        percent = tmp$group_b_percent,
        stringsAsFactors = FALSE
      )
    )
  }

  subgroup_reporting <- subgroup_reporting[!is.na(subgroup_reporting$domain) & subgroup_reporting$domain != "", ]

  if (nrow(subgroup_reporting) > 0) {
    subgroup_reporting$domain_label <- factor(subgroup_reporting$domain_label, levels = unname(domain_labels[domain_levels]))
    subgroup_reporting$subgroup <- factor(
      subgroup_reporting$subgroup,
      levels = rev(c("Post-ChatGPT: Yes", "Post-ChatGPT: No", "Generative AI: Yes", "Generative AI: No"))
    )
    subgroup_reporting$percent_label <- paste0(round(subgroup_reporting$percent), "%")

    figure7b <- ggplot2::ggplot(subgroup_reporting, ggplot2::aes(x = domain_label, y = subgroup, fill = percent)) +
      ggplot2::geom_tile(colour = "white", linewidth = 0.85) +
      ggplot2::geom_text(ggplot2::aes(label = percent_label), size = 3.6, colour = "#4D4D4D") +
      ggplot2::scale_fill_gradient(low = "#E7EDF5", high = "#3E6E9E", name = "Yes (%)") +
      ggplot2::labs(title = "B", x = NULL, y = NULL) +
      base_theme +
      ggplot2::theme(
        axis.text.x = ggplot2::element_text(angle = 45, hjust = 1, vjust = 1),
        panel.grid = ggplot2::element_blank()
      )
  }
}

if (exists("figure7a") && exists("figure7b")) {
  need_packages(c("patchwork"))
  figure7 <- figure7a / figure7b + patchwork::plot_layout(heights = c(0.85, 1.15))
  save_plot(figure7, "Figure7_fulltext_reporting_domains", width = 8, height = 8)
}
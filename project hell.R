script_dir <- tryCatch({
  if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    dirname(rstudioapi::getSourceEditorContext()$path)
  } else getwd()
}, error = function(e) getwd())
if (nzchar(script_dir) && dir.exists(script_dir)) setwd(script_dir)

needed_assets <- c("background.jpg", "sidebar-paper.png", "tower-deco.png",
                   "overview.png", "Dashboard.png", "dashboardpurple.png",
                   "database.png", "visuals.png", "machine.png", "about.png",
                   "credits.png", "castle.png", "stars.png")
all_files <- list.files(".", recursive = TRUE, all.files = FALSE)
all_files <- all_files[grepl("\\.(png|jpe?g|webp|gif|svg)$", all_files, ignore.case = TRUE)]
norm <- function(x) gsub("[^a-z0-9]", "", tolower(tools::file_path_sans_ext(basename(x))))
resolve_asset <- function(name) {
  if (file.exists(name)) return(name)
  hit <- all_files[tolower(basename(all_files)) == tolower(basename(name))]
  if (length(hit) == 0) hit <- all_files[norm(all_files) == norm(name)]
  if (length(hit) == 0) hit <- all_files[grepl(norm(name), norm(all_files), fixed = TRUE)]
  if (length(hit) > 0) return(hit[1])
  NA_character_
}
asset_map <- vapply(needed_assets, resolve_asset, character(1))
message("---- image check (working folder: ", getwd(), ") ----")
for (nm in needed_assets) {
  message(sprintf("%-22s -> %s", nm, ifelse(is.na(asset_map[[nm]]), "NOT FOUND", asset_map[[nm]])))
}
if (anyNA(asset_map)) {
  warning("Not found: ", paste(names(asset_map)[is.na(asset_map)], collapse = ", "),
          ". Put them in the folder shown above.", call. = FALSE)
}
use_assets <- function(txt) {
  for (nm in needed_assets) {
    if (is.na(asset_map[[nm]])) next
    txt <- gsub(paste0('src="', nm, '"'), paste0('src="', asset_map[[nm]], '"'), txt, fixed = TRUE)
    txt <- gsub(paste0('url("', nm, '")'), paste0('url("', asset_map[[nm]], '")'), txt, fixed = TRUE)
  }
  txt
}

DESIGN_W <- 1177
DESIGN_H <- 737

routes <- c(
  "overview"         = "index.html",
  "dashboard"        = "dashboard.html",
  "database"         = "database.html",
  "visualization"    = "visualization.html",
  "machine-learning" = "machine-learning.html",
  "about"            = "about.html",
  "credits"          = "credits.html"
)

max_table_rows <- 100000L
table_page_size <- 50
apriori_top_n <- 6

raw_csv <- NULL

tree_vars <- c("Bedrooms", "Bathrooms", "Living_Area", "Land_Area", "Floors", "Condition", "Year_Built")

report_lines <- character(0)
say <- function(...) { txt <- paste0(...); report_lines <<- c(report_lines, txt); message(txt) }
say_block <- function(title) say("\n", strrep("=", 70), "\n", title, "\n", strrep("=", 70))
say_lines <- function(title, lines) { if (nzchar(title)) say(title); for (l in lines) say("  ", l) }

csv_all <- list.files(".", pattern = "\\.csv$", recursive = TRUE, ignore.case = TRUE)
csv_house <- csv_all[grepl("^house_price", basename(csv_all), ignore.case = TRUE) &
                       !grepl("clean", basename(csv_all), ignore.case = TRUE)]
if (is.null(raw_csv)) {
  if (length(csv_house) == 0) {
    stop("Could not find the raw data file (House_Price*.csv) in ", getwd(),
         ". Put it next to this script, or set raw_csv <- \"path/to/file.csv\" in the settings.",
         call. = FALSE)
  }
  raw_csv <- csv_house[1]
}
message("Raw data file: ", raw_csv)

raw_properties <- read.csv(raw_csv, na.strings = c("NA", "NaN", "", " "))

col_meaning <- c(
  ID          = "Identifier of the sale (a label, not a measurement)",
  Price       = "Selling price of the house in US dollars (the target variable)",
  Bedrooms    = "Number of bedrooms",
  Bathrooms   = "Number of bathrooms (halves are allowed, e.g. 1.5)",
  Living_Area = "Interior living space (square feet)",
  Land_Area   = "Size of the plot of land (square feet)",
  Floors      = "Number of floors (levels) of the house",
  Condition   = "Condition rating of the property, 1 (poor) to 5 (excellent)",
  Year_Built  = "Year in which the house was built"
)
say_block("1. DATA UNDERSTANDING")
say("File: ", raw_csv)
say("Dimensions: ", nrow(raw_properties), " rows x ", ncol(raw_properties), " columns")
say("Unit of one row: ONE house sale (one property sold at one price)")
say_lines("Data types (str):", capture.output(str(raw_properties)))
say_lines("Descriptive statistics (summary):", capture.output(summary(raw_properties)))
say_lines("Meaning of each column:",
          sprintf("%-18s %-10s %s", names(raw_properties),
                  vapply(raw_properties, function(x) class(x)[1], character(1)),
                  ifelse(names(raw_properties) %in% names(col_meaning), col_meaning[names(raw_properties)],
                         "(add the meaning of this column from the data description)")))

clean_data <- function(df) {
  d <- df
  d$.rid <- seq_len(nrow(d))
  flag <- rep("", nrow(d))
  data_cols <- setdiff(names(d), ".rid")
  
  cleaned_df <- d[!duplicated(d[, data_cols]), ]
  flag[setdiff(d$.rid, cleaned_df$.rid)] <- "dup"
  
  ids_before <- cleaned_df$.rid
  cleaned_df <- na.omit(cleaned_df)
  flag[setdiff(ids_before, cleaned_df$.rid)] <- "na"
  
  n_price_out <- length(boxplot.stats(cleaned_df$Price)$out)
  
  bad <- cleaned_df$Bedrooms == 0 | cleaned_df$Bathrooms == 0 | cleaned_df$Bedrooms > 15
  flag[cleaned_df$.rid[bad]] <- "out"
  dd <- cleaned_df[!bad, ]
  
  dd$.rid <- NULL
  attr(dd, "na.action") <- NULL
  rownames(dd) <- NULL
  list(data = dd, flags = flag, n_in = nrow(df), n_out = nrow(dd),
       n_dup = sum(flag == "dup"), n_na = sum(flag == "na"), n_bad = sum(flag == "out"),
       n_price_out = n_price_out)
}

clean_result <- clean_data(raw_properties)
properties <- clean_result$data
message(sprintf("Cleaning: %d rows -> %d rows", clean_result$n_in, clean_result$n_out))

cleaned_csv <- "House_Price_Cleaned.csv"
write.csv(properties, cleaned_csv, row.names = FALSE)
message("Cleaned dataset saved: ", normalizePath(cleaned_csv, mustWork = FALSE))

id_like <- grep("^(id|.*_id|zip.*|postal.*)$", names(properties), ignore.case = TRUE, value = TRUE)

say_block("2. DATA CLEANING REPORT")
say("Rows BEFORE cleaning                                 : ", clean_result$n_in)
say("Duplicate rows removed                               : ", clean_result$n_dup)
say("Rows with missing values (NA / NaN / blank) removed  : ", clean_result$n_na)
say("Rows with impossible Bedrooms / Bathrooms removed    : ", clean_result$n_bad,
    "  (0 bedrooms, 0 bathrooms or more than 15 bedrooms)")
say("Rows AFTER cleaning                                  : ", clean_result$n_out,
    "  (", clean_result$n_in - clean_result$n_out, " removed in total)")
num_cols <- names(properties)[vapply(properties, is.numeric, logical(1))]
out_tab <- data.frame(Column = num_cols,
                      Outliers = vapply(num_cols, function(cn) length(boxplot.stats(properties[[cn]])$out), numeric(1)),
                      row.names = NULL)
out_tab$Percent <- round(100 * out_tab$Outliers / nrow(properties), 1)
say_lines("Outlier inspection (1.5 x IQR rule on the cleaned data):", capture.output(print(out_tab, row.names = FALSE)))
say("OUTLIER DECISION: Price, Living_Area and Land_Area outliers are KEPT - they are real (large or luxury)")
say("  sales, not errors, and removing them would hide the top of the market. Only impossible values")
say("  (0 bedrooms, 0 bathrooms, more than 15 bedrooms) were removed because they are data-entry errors.")
say("Columns removed from the cleaned file: none (all ", ncol(properties), " columns are kept).")
say("Columns left out of the correlation analysis: ", if (length(id_like)) paste(id_like, collapse = ", ") else "none found",
    " (identifiers / postal codes are labels, so their correlation with Price has no meaning).")

algo_errors <- list()
apriori_extra <- list()
ensure_pkg <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    message("Package '", pkg, "' is missing - installing it (one time only, may take a few minutes) ...")
    install.packages(pkg, repos = "https://cloud.r-project.org", quiet = TRUE)
  }
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop("package '", pkg, "' could not be installed - run install.packages(\"", pkg, "\") in the console",
         call. = FALSE)
  }
}

run_apriori <- function(data) {
  ensure_pkg("arules")
  suppressPackageStartupMessages(library(arules))
  
  q_price  <- quantile(data$Price,       probs = c(1/3, 2/3))
  q_living <- quantile(data$Living_Area, probs = c(1/3, 2/3))
  q_land   <- quantile(data$Land_Area,   probs = c(1/3, 2/3))
  
  house_cat <- data.frame(
    Price = as.factor(ifelse(data$Price <= q_price[1], "Low",
                             ifelse(data$Price <= q_price[2], "Medium", "High"))),
    
    Living_Area = as.factor(ifelse(data$Living_Area <= q_living[1], "Small",
                                   ifelse(data$Living_Area <= q_living[2], "Medium", "Large"))),
    
    Land_Area = as.factor(ifelse(data$Land_Area <= q_land[1], "Small",
                                 ifelse(data$Land_Area <= q_land[2], "Medium", "Large"))),
    
    Year_Built = as.factor(ifelse(data$Year_Built <= 1960, "Old",
                                  ifelse(data$Year_Built <= 1990, "Mid_Age", "Modern"))),
    
    Bedrooms = as.factor(ifelse(data$Bedrooms <= 2, "Few_1_2",
                                ifelse(data$Bedrooms == 3, "Three", "Many_4plus"))),
    
    Bathrooms = as.factor(ifelse(data$Bathrooms <= 1.5, "Basic",
                                 ifelse(data$Bathrooms <= 2.5, "Standard", "Luxury"))),
    
    Floors = as.factor(ifelse(data$Floors == 1, "Single_Floor", "Multi_Floor")),
    
    Condition = as.factor(ifelse(data$Condition <= 3, "Average",
                                 ifelse(data$Condition == 4, "Good", "Excellent")))
  )
  
  trans <- as(house_cat, "transactions")
  
  price_rules <- apriori(trans,
                         parameter = list(supp = 0.05, conf = 0.60, minlen = 2),
                         appearance = list(default = "lhs",
                                           rhs = c("Price=Low", "Price=Medium", "Price=High")),
                         control = list(verbose = FALSE))
  price_rules <- subset(price_rules, lift > 1.0)
  price_rules <- price_rules[!is.redundant(price_rules)]
  price_rules_sorted <- sort(price_rules, by = "lift", decreasing = TRUE)
  
  itemsets <- apriori(trans, parameter = list(supp = 0.05, minlen = 2, target = "frequent itemsets"),
                      control = list(verbose = FALSE))
  sets_df <- as(head(sort(itemsets, by = "support", decreasing = TRUE), 10), "data.frame")
  apriori_extra$itemsets   <<- data.frame(Itemset = as.character(sets_df$items), Support = round(sets_df$support, 3))
  apriori_extra$n_itemsets <<- length(itemsets)
  
  grid <- expand.grid(Support = c(0.02, 0.05, 0.10), Confidence = c(0.5, 0.6, 0.8))
  grid$Rules <- vapply(seq_len(nrow(grid)), function(i) {
    r <- apriori(trans, parameter = list(supp = grid$Support[i], conf = grid$Confidence[i], minlen = 2),
                 appearance = list(default = "lhs", rhs = c("Price=Low", "Price=Medium", "Price=High")),
                 control = list(verbose = FALSE))
    as.numeric(length(subset(r, lift > 1.0)))
  }, numeric(1))
  apriori_extra$sensitivity <<- grid
  
  rd <- as(price_rules_sorted, "data.frame")
  data.frame(Rule = as.character(rd$rules),
             Support = rd$support, Confidence = rd$confidence, Lift = rd$lift,
             stringsAsFactors = FALSE)
}

run_tree <- function(data) {
  for (pkg in c("rpart", "caret")) ensure_pkg(pkg)
  suppressPackageStartupMessages({ library(rpart); library(caret) })
  
  cuts <- quantile(data$Price, probs = c(0, 1/3, 2/3, 1), na.rm = TRUE)
  data$Price_Class <- cut(data$Price, breaks = cuts,
                          labels = c("Low", "Medium", "High"), include.lowest = TRUE)
  data$Price_Class <- factor(data$Price_Class, levels = c("Low", "Medium", "High"))
  vars_used <- intersect(tree_vars, names(data))
  dt_df <- na.omit(data[, c(vars_used, "Price_Class")])
  
  for (col in names(dt_df)) {
    if (is.character(dt_df[[col]])) dt_df[[col]] <- as.factor(dt_df[[col]])
  }
  
  set.seed(123)
  idx <- createDataPartition(dt_df$Price_Class, p = 0.8, list = FALSE)
  train_set <- dt_df[idx, ]
  test_set  <- dt_df[-idx, ]
  
  tree_model <- rpart(Price_Class ~ ., data = train_set, method = "class",
                      control = rpart.control(minsplit = 20, cp = 0.01, maxdepth = 5))
  
  preds <- predict(tree_model, newdata = test_set, type = "class")
  cm <- table(Actual = test_set$Price_Class, Predicted = preds)
  list(model = tree_model, cm = cm, accuracy = sum(diag(cm)) / sum(cm), vars = vars_used,
       recall = diag(cm) / rowSums(cm), precision = diag(cm) / colSums(cm),
       importance = tree_model$variable.importance, cuts = cuts)
}

apriori_rules <- tryCatch(run_apriori(properties), error = function(e) {
  algo_errors$apriori <<- conditionMessage(e)
  message("!! Apriori skipped: ", conditionMessage(e)); NULL })
tree_res <- tryCatch(run_tree(properties), error = function(e) {
  algo_errors$tree <<- conditionMessage(e)
  message("!! Decision tree skipped: ", conditionMessage(e)); NULL })
if (is.null(apriori_rules)) {
  apriori_rules <- data.frame(Rule = character(0), Support = numeric(0),
                              Confidence = numeric(0), Lift = numeric(0), stringsAsFactors = FALSE)
}
message(sprintf("Apriori rules: %d | Tree test accuracy: %s", nrow(apriori_rules),
                if (is.null(tree_res)) "n/a" else sprintf("%.1f%%", tree_res$accuracy * 100)))

say_block("3. APRIORI RESULTS  (min support 5%, min confidence 60%, lift > 1)")
if (!is.null(apriori_extra$itemsets)) {
  say(apriori_extra$n_itemsets, " frequent itemsets (2+ items) found. The 10 most frequent:")
  say_lines("", capture.output(print(apriori_extra$itemsets, row.names = FALSE)))
}
say(nrow(apriori_rules), " rules predict the price category. Top 5 by lift:")
say_lines("", capture.output(print(head(apriori_rules, 5), row.names = FALSE)))
if (nrow(apriori_rules) > 0) write.csv(apriori_rules, "apriori_rules.csv", row.names = FALSE)
if (!is.null(apriori_extra$sensitivity)) {
  say_lines("Number of rules (lift > 1) for different thresholds:", capture.output(print(apriori_extra$sensitivity, row.names = FALSE)))
  say("Reading: higher support / confidence -> fewer but more reliable rules; lower values -> many more, weaker rules.")
}

say_block("4. DECISION TREE RESULTS")
if (!is.null(tree_res)) {
  money <- function(x) paste0("$", format(round(x), big.mark = ",", scientific = FALSE))
  say("Price_Class cut-offs (tertiles): Low <= ", money(tree_res$cuts[2]), " < Medium <= ",
      money(tree_res$cuts[3]), " < High")
  say("Predictors used (Price excluded): ", paste(tree_res$vars, collapse = ", "))
  say(sprintf("Test accuracy: %.1f%%", tree_res$accuracy * 100))
  say_lines("Confusion matrix (rows = actual, columns = predicted):", capture.output(print(tree_res$cm)))
  cls_tab <- data.frame(Class = names(tree_res$recall), Recall_pct = round(100 * tree_res$recall, 1),
                        Precision_pct = round(100 * tree_res$precision, 1), row.names = NULL)
  say_lines("Per-class results (Recall = share of the real class found, Precision = share of predictions that are right):",
            capture.output(print(cls_tab, row.names = FALSE)))
  if (!is.null(tree_res$importance)) {
    say_lines("Variable importance (higher = more useful for the splits):", capture.output(print(round(tree_res$importance, 1))))
  }
  say("Limitations: one random 80/20 split (seed 123); depth limited to 5 to stay readable; classes are cut by")
  say("  price tertiles so houses near a cut-off are easily confused (usually the Medium class - see recall);")
  say("  only the columns available in the CSV are used (no location / neighbourhood information).")
} else say("Decision tree could not be computed: ", algo_errors$tree)

options(scipen = 999)

render_png <- function(file, w, h, draw) {
  tryCatch({
    png(file, width = w * 2, height = h * 2, res = 192, bg = "transparent",
        type = if (isTRUE(capabilities("cairo"))) "cairo" else "windows")
    tryCatch(draw(), finally = dev.off())
    invisible(TRUE)
  }, error = function(e) {
    message("!! Plot skipped (", file, "): ", conditionMessage(e))
    invisible(FALSE)
  })
}

viz_scatter <- function(df, xv, yv, main, xlab, ylab, pt, ink, fg, ylab_line = 3, mar_left = 5.5) {
  par(mar = c(4.5, mar_left, 3, 1), col = ink, fg = fg,
      col.main = ink, col.axis = ink, col.lab = ink)
  plot(x = df[[xv]], y = df[[yv]], main = main, xlab = xlab, ylab = "",
       col = adjustcolor(pt, alpha.f = 0.6), pch = 16, las = 1)
  mtext(ylab, side = 2, line = ylab_line, col = ink)
}

viz_box <- function(df, xv, main, xlab, fill, ink, fg) {
  par(mar = c(4.5, 6, 3, 1), col = ink, fg = fg,
      col.main = ink, col.axis = ink, col.lab = ink)
  boxplot(df$Price ~ df[[xv]], col = fill, border = ink, outcol = adjustcolor(ink, 0.5),
          outpch = 16, outcex = 0.4, main = main, xlab = xlab, ylab = "", yaxt = "n", las = 1)
  at <- pretty(df$Price, n = 5)
  axis(2, at = at, labels = paste0("$", at / 1000000, "M"), las = 1)
  mtext("Price", side = 2, line = 4.3, col = ink)
}

plot_corr <- function(df) {
  ensure_pkg("corrplot")
  num <- df[, sapply(df, is.numeric), drop = FALSE]
  num <- num[, setdiff(names(num), id_like), drop = FALSE]
  cor_matrix <- cor(num, method = "pearson")
  web_colors <- colorRampPalette(c("#350B1D", "#714D4E", "#FFF4EB", "#F1DABF", "#D7B691"))(200)
  par(col = "#350B1D", fg = "#714D4E", col.main = "#350B1D")
  corrplot::corrplot(cor_matrix,
                     method = "color",
                     type = "upper",
                     col = web_colors,
                     addCoef.col = "#350B1D",
                     number.cex = 0.8,
                     tl.col = "#350B1D",
                     tl.srt = 45,
                     addgrid.col = "white",
                     title = "Correlation Between Numerical Attributes",
                     mar = c(0, 0, 2, 0))
}

period_labels <- c("Old (1900-49)", "Mid-century (1950-79)", "Modern (1980-99)", "Recent (2000+)")
period_breaks <- function(df) c(1899, 1949, 1979, 1999, max(2015, max(df$Year_Built)))
plot_period <- function(df) {
  df$Construction_Period <- cut(df$Year_Built, breaks = period_breaks(df), labels = period_labels)
  par(mar = c(4.5, 5.5, 3, 1), col = "#350B1D", col.main = "#350B1D", fg = "#714D4E")
  boxplot(Price ~ Construction_Period,
          data = df,
          col = c("#D7B691", "#F1DABF", "#714D4E", "#350B1D"),
          border = "#714D4E",
          medcol = "#FFF4EB",
          whiskcol = "#714D4E",
          staplecol = "#714D4E",
          outcol = "#350B1D",
          main = "Construction Period vs House Price",
          xlab = "Construction Period",
          ylab = "",
          yaxt = "n",
          col.axis = "#350B1D",
          col.lab = "#350B1D")
  price_ticks <- pretty(df$Price, n = 5)
  axis(2, at = price_ticks,
       labels = paste0("$", price_ticks / 1000000, "M"),
       las = 1, col = "#714D4E", col.axis = "#350B1D")
  mtext("House Price", side = 2, line = 4, col = "#350B1D")
}

plot_hist <- function(df) {
  par(mar = c(4.5, 5.5, 3, 1), col = "#350B1D", fg = "#714D4E",
      col.main = "#350B1D", col.axis = "#350B1D", col.lab = "#350B1D")
  hist(df$Price, col = "#350b1d", border = "white", main = "Price Distribution",
       xlab = "Price", ylab = "Number of Houses", las = 1)
}

plot_dash_hist <- function(df) {
  par(cex = 0.6)
  par(mar = c(3.6, 4.2, 2.6, 0.8), mgp = c(2.4, 0.6, 0), col = "#350B1D", fg = "#714D4E",
      col.main = "#350B1D", col.axis = "#350B1D", col.lab = "#350B1D")
  hist(df$Price, col = "#350b1d", border = "white", main = "Price Distribution",
       xlab = "Price", ylab = "Number of Houses", xaxt = "n", las = 1)
  at <- pretty(df$Price, n = 4)
  axis(1, at = at, labels = paste0("$", at / 1000000, "M"))
}

plot_dash_scatter <- function(df) {
  par(cex = 0.6)
  par(mar = c(3.6, 4.6, 2.6, 0.8), mgp = c(2.6, 0.6, 0), col = "#FFF4EB", fg = "#F1DABF",
      col.main = "#FFF4EB", col.axis = "#FFF4EB", col.lab = "#FFF4EB")
  plot(x = df$Living_Area, y = df$Price, main = "Price vs Living Area",
       xlab = "Living Area", ylab = "Price", col = adjustcolor("#d7b691", 0.6),
       pch = 16, cex = 0.7, yaxt = "n")
  at <- pretty(df$Price, n = 4)
  axis(2, at = at, labels = paste0("$", at / 1000000, "M"), las = 1)
}

render_png("viz_corr.png",   540, 484, function() plot_corr(properties))
render_png("viz_period.png", 842, 384, function() plot_period(properties))
render_png("viz_hist.png",   390, 294, function() plot_hist(properties))
render_png("viz_bedroom.png", 390, 294, function() {
  viz_box(properties, "Bedrooms", "Price by Number of Bedrooms", "Number of Bedrooms",
          "#d7b691", "#350B1D", "#714D4E")
})
render_png("viz_condition.png", 390, 294, function() {
  viz_box(properties, "Condition", "Price by Condition Rating", "Condition 1 (Poor) - 5 (Excellent)",
          "#a56b7e", "#FFF4EB", "#F1DABF")
})

render_png("viz_living.png", 390, 294, function() {
  viz_scatter(properties, "Living_Area", "Price", "Price vs Living Area", "Living Area",
              "Price", "#d7b691", "#FFF4EB", "#F1DABF", ylab_line = 5.6, mar_left = 7.2)
})
render_png("dash_hist.png",    240, 231, function() plot_dash_hist(properties))
render_png("dash_scatter.png", 239, 231, function() plot_dash_scatter(properties))

say_block("5. VISUALIZATION FINDINGS")
money_k <- function(x) paste0("$", format(round(x), big.mark = ",", scientific = FALSE))
hh <- hist(properties$Price, plot = FALSE)
top_bin <- which.max(hh$counts)
say("Price distribution: the most frequent price range is ", money_k(hh$breaks[top_bin]), " - ", money_k(hh$breaks[top_bin + 1]),
    " (", hh$counts[top_bin], " houses = ", round(100 * hh$counts[top_bin] / nrow(properties), 1), "%).")
say("Price: median ", money_k(median(properties$Price)), " | mean ", money_k(mean(properties$Price)),
    " | max ", money_k(max(properties$Price)),
    if (mean(properties$Price) > median(properties$Price)) "  -> mean > median: right-skewed (a few very expensive houses)." else "")
say_lines("Median price by number of bedrooms:", capture.output(print(round(tapply(properties$Price, properties$Bedrooms, median)))))
say_lines("Median price by condition rating:", capture.output(print(round(tapply(properties$Price, properties$Condition, median)))))
say("Living area vs price: correlation = ", round(cor(properties$Living_Area, properties$Price), 3))
cor_num <- properties[, setdiff(num_cols, id_like), drop = FALSE]
cor_price <- cor(cor_num, use = "pairwise.complete.obs")[, "Price"]
cor_price <- cor_price[names(cor_price) != "Price"]
say_lines("Correlation of each numerical attribute with Price (strongest first):",
          capture.output(print(round(cor_price[order(-abs(cor_price))], 3))))
per <- cut(properties$Year_Built, breaks = period_breaks(properties), labels = period_labels)
say_lines("Median price by construction period:", capture.output(print(round(tapply(properties$Price, per, median)))))
say_lines("Unusual (outlier) prices per construction period:",
          capture.output(print(tapply(properties$Price, per, function(x) length(boxplot.stats(x)$out)))))
say("Houses built outside 1900-", max(2015, max(properties$Year_Built)), " (not in any period): ", sum(is.na(per)))
writeLines(report_lines, "analysis_results.txt", useBytes = TRUE)
message("All results saved to analysis_results.txt")

viz_img <- function(file, alt) {
  if (file.exists(file)) sprintf('<img class="viz-img" src="%s" alt="%s" />', file, alt)
  else '<div class="algo-missing">This plot could not be drawn</div>'
}

team <- data.frame(
  Name = c("Ayat Fawzy Hussein", "Yousef Mostafa Abdelwanees", "Mohab Alaa Fathy",
           "Mohand Hamdy Ahmed", "Youanna Romany Hanna",
           "Belal Ahmed Mohamed", "Maryam Sayed Aly"),
  Id = c("2401264476", "2401266685", "2401265088", "2401262988", "2401264718",
         "2401263831", "2401268617"),
  Role = c("Front-End Developer & UI Designer",
           "GUI Back-End & Logic Developer",
           "Data Cleaning & Preparation",
           "Machine Learning: Apriori & Decision Tree",
           "Machine Learning: Apriori & Decision Tree",
           "Data Visualization: Plots & Charts",
           "Data Visualization: Plots & Charts"),
  stringsAsFactors = FALSE
)

esc_xml <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  gsub(">", "&gt;", x, fixed = TRUE)
}
esc_json <- function(x) {
  x <- gsub("\\", "\\\\", x, fixed = TRUE)
  x <- gsub("\"", "\\\"", x, fixed = TRUE)
  x <- gsub("[\r\n\t]", " ", x)
  gsub("</", "<\\/", x, fixed = TRUE)
}

fill <- function(tpl, ...) {
  vals <- list(...)
  for (k in names(vals)) {
    key <- paste0("{{", k, "}}")
    repeat {
      pos <- regexpr(key, tpl, fixed = TRUE)
      if (pos < 1) break
      tpl <- paste0(substr(tpl, 1, pos - 1), vals[[k]],
                    substr(tpl, pos + attr(pos, "match.length"), nchar(tpl)))
    }
  }
  tpl
}

fmt_int <- function(x) {
  s <- formatC(x, format = "d", big.mark = ",")
  s[is.na(x)] <- NA_character_
  s
}
fmt_display <- function(d) {
  for (col in intersect("Price", names(d))) {
    s <- fmt_int(d[[col]])
    d[[col]] <- ifelse(is.na(s), NA_character_, paste0("$", s))
  }
  for (col in intersect(c("Living_Area", "Land_Area"), names(d))) d[[col]] <- fmt_int(d[[col]])
  d
}
df_rows_json <- function(d) {
  if (nrow(d) == 0) return("[]")
  cells <- lapply(d, function(col) {
    v <- as.character(col)
    v[is.na(v)] <- "NA"
    paste0('"', esc_json(v), '"')
  })
  paste0("[", paste0("[", do.call(paste, c(unname(cells), sep = ",")), "]", collapse = ","), "]")
}
df_cols_json <- function(d) {
  paste0("[", paste0('"', esc_json(gsub("_", " ", names(d))), '"', collapse = ","), "]")
}
chr_json <- function(x) paste0("[", paste0('"', esc_json(x), '"', collapse = ","), "]")

torn_polygon <- function(w, h, r = 46, step = 7, amp = 2.6) {
  seg_line <- function(x1, y1, x2, y2) {
    n <- max(2, round(sqrt((x2 - x1)^2 + (y2 - y1)^2) / step))
    t <- seq(0, 1, length.out = n + 1)[-(n + 1)]
    cbind(x1 + (x2 - x1) * t, y1 + (y2 - y1) * t)
  }
  seg_arc <- function(cx, cy, a1, a2) {
    n <- max(4, round(r * pi / 2 / step))
    a <- seq(a1, a2, length.out = n + 1)[-(n + 1)] * pi / 180
    cbind(cx + r * cos(a), cy + r * sin(a))
  }
  pts <- rbind(
    seg_line(r, 0, w - r, 0),     seg_arc(w - r, r, -90, 0),
    seg_line(w, r, w, h - r),     seg_arc(w - r, h - r, 0, 90),
    seg_line(w - r, h, r, h),     seg_arc(r, h - r, 90, 180),
    seg_line(0, h - r, 0, r),     seg_arc(r, r, 180, 270))
  dx <- w / 2 - pts[, 1]; dy <- h / 2 - pts[, 2]
  len <- sqrt(dx^2 + dy^2)
  push <- runif(nrow(pts), 0, amp * 2)
  x <- pts[, 1] + dx / len * push
  y <- pts[, 2] + dy / len * push
  paste0("polygon(", paste0(sprintf("%.1fpx %.1fpx", x, y), collapse = ", "), ")")
}

nav_items <- list(
  list(id = "overview", top = 172, title = "Overview", desc = "Welcome page. Introduction", icon = "overview.png"),
  list(id = "dashboard", top = 226, title = "Dashboard", desc = "All key findings at a glance", icon = "Dashboard.png"),
  list(id = "database", top = 280, title = "Database", desc = "Full cleaned dataset table", icon = "database.png"),
  list(id = "visualization", top = 334, title = "Visualization", desc = "Graphs, plots and insights", icon = "visuals.png"),
  list(id = "machine-learning", top = 384, title = "Machine Learning", desc = "Apriori and decision tree", icon = "machine.png"),
  list(id = "about", top = 431, title = "About", desc = "Project summary and research questions", icon = "about.png"),
  list(id = "credits", top = 485, title = "Credits", desc = "Team members and contributions", icon = "credits.png")
)

sidebar_html <- function(active) {
  items <- vapply(nav_items, function(it) {
    cls <- if (it$id == active) "nav-item active" else "nav-item"
    sprintf(
      '      <a class="%s" href="%s" style="top:%dpx" data-section="%s">
        <img class="nav-icon" src="%s" alt="" />
        <span class="nav-title">%s</span>
        <span class="nav-desc">%s</span>
      </a>',
      cls, routes[[it$id]], it$top, it$id, it$icon, it$title, it$desc)
  }, character(1))
  paste0(
    '  <aside class="sidebar">
    <div class="hline h1"></div>
    <div class="hline h2"></div>
    <div class="vline v1"></div>
    <div class="vline v2"></div>
    <div class="vline v3"></div>
    <div class="brand-name">AUREA</div>
    <div class="brand-sub">Navigation</div>
    <nav>
', paste(items, collapse = "\n"), '
    </nav>
    <img class="tower" src="tower-deco.png" alt="" />
  </aside>
  <div class="fiber"></div>
  <img class="swirl" src="sidebar-paper.png" alt="" />')
}

card_items <- list(
  list(cls = "c1", target = "database", title = "Database",
       desc = "All your data in one place<br />Easy to clean", icon = "database.png"),
  list(cls = "c2", target = "machine-learning", title = "Machine learning",
       desc = "Check our algorithms<br />and decision tree", icon = "machine.png"),
  list(cls = "c3", target = "visualization", title = "Visuals",
       desc = "Simple charts are easier<br />to read", icon = "visuals.png"),
  list(cls = "c4", target = "dashboard", title = "Dashboard",
       desc = "Everything at one<br />glance", icon = "dashboardpurple.png"),
  list(cls = "c5", target = "credits", title = "Credits",
       desc = "Meet our team members", icon = "credits.png")
)
cards_html <- paste(vapply(card_items, function(cd) {
  sprintf(
    '    <a class="card %s" href="%s" data-target="%s">
      <img class="card-icon" src="%s" alt="" />
      <div class="card-text"><h3>%s</h3><p>%s</p></div>
    </a>',
    cd$cls, routes[[cd$target]], cd$target, cd$icon, cd$title, cd$desc)
}, character(1)), collapse = "\n")

build_apriori_svg <- function(rules) {
  rules <- head(rules[order(-rules$Lift), ], apriori_top_n)
  n <- nrow(rules)
  if (n == 0) {
    return('<svg class="ch dark-text" viewBox="0 0 340 185" xmlns="http://www.w3.org/2000/svg"><text class="ttl" x="170" y="18" text-anchor="middle" font-size="12.5">Apriori Rules (Support vs. Confidence)</text><text x="170" y="100" text-anchor="middle" font-size="11">No rules available</text></svg>')
  }
  x0 <- 38; y0 <- 36; w <- 282; h <- 92
  gw <- w / n; bw <- min(gw * 0.3, 22)
  bars <- character(n)
  for (i in seq_len(n)) {
    gx <- x0 + (i - 1) * gw + (gw - 2 * bw - 4) / 2
    sh <- rules$Support[i] * h; ch <- rules$Confidence[i] * h
    bars[i] <- sprintf(
      '<g><title>%s | supp %.2f, conf %.2f, lift %.2f</title><rect x="%.1f" y="%.1f" width="%.1f" height="%.1f" rx="3" fill="#350b1d" /><rect x="%.1f" y="%.1f" width="%.1f" height="%.1f" rx="3" fill="#f0b49a" stroke="#350b1d" stroke-width="0.8" /><text x="%.1f" y="%g" text-anchor="middle" font-size="10" font-weight="700">R%d</text></g>',
      esc_xml(rules$Rule[i]), rules$Support[i], rules$Confidence[i], rules$Lift[i],
      gx, y0 + h - sh, bw, sh, gx + bw + 4, y0 + h - ch, bw, ch,
      gx + bw + 2, y0 + h + 14, i)
  }
  sprintf(
    '<svg class="ch dark-text" viewBox="0 0 340 185" xmlns="http://www.w3.org/2000/svg">
  <text class="ttl" x="170" y="18" text-anchor="middle" font-size="12.5">Apriori Rules (Support vs. Confidence)</text>
  <line x1="%g" y1="%g" x2="%g" y2="%g" stroke="rgba(44,15,38,.45)" />
  <line x1="%g" y1="%g" x2="%g" y2="%g" stroke="rgba(44,15,38,.45)" />
  <text x="%g" y="%g" text-anchor="end" font-size="9">1.0</text>
  <text x="%g" y="%g" text-anchor="end" font-size="9">0.0</text>
  %s
  <rect x="85" y="158" width="10" height="10" rx="2" fill="#350b1d" /><text x="100" y="167" font-size="9.5">Support</text>
  <rect x="175" y="158" width="10" height="10" rx="2" fill="#f0b49a" stroke="#350b1d" stroke-width="0.8" /><text x="190" y="167" font-size="9.5">Confidence</text>
</svg>',
    x0, y0, x0, y0 + h, x0, y0 + h, x0 + w, y0 + h,
    x0 - 5, y0 + 7, x0 - 5, y0 + h, paste(bars, collapse = "\n  "))
}

page_header <- function(icon, title, sub, il, it, ih, tl, tt, st) {
  sprintf(
    '  <img class="pg-icon" src="%s" alt="" style="left:%gpx;top:%gpx;height:%gpx" />
  <h2 class="pg-title" style="left:%gpx;top:%gpx">%s</h2>
  <p class="pg-sub" style="left:%gpx;top:%gpx">%s</p>',
    icon, il, it, ih, tl, tt, title, tl, st, sub)
}

leaf_colors <- list(Low = c("#f8e3c0", "#350b1d"),
                    Medium = c("#a56b7e", "#fff1ea"),
                    High = c("#350b1d", "#f0b49a"))
leaf_style <- function(cls) {
  s <- leaf_colors[[cls]]
  if (is.null(s)) c("#f0b49a", "#350b1d") else s
}

tree_from_rpart <- function(fit) {
  fr <- fit$frame
  ids <- as.integer(rownames(fr))
  lab <- labels(fit)
  lvl <- attr(fit, "ylevels")
  k <- length(lvl)
  build <- function(id, edge) {
    i <- match(id, ids)
    if (as.character(fr$var[i]) == "<leaf>") {
      cls <- lvl[fr$yval[i]]
      pct <- tryCatch(round(100 * fr$yval2[i, 1 + k + fr$yval[i]]), error = function(e) NA)
      sub <- paste0("n=", fr$n[i], if (!is.na(pct)) paste0(" (", pct, "%)") else "")
      return(list(edge = edge, label = cls, sub = sub, children = list()))
    }
    left <- 2 * id
    right <- 2 * id + 1
    list(edge = edge, label = trimws(lab[match(left, ids)]), sub = "",
         children = list(build(left, "yes"), build(right, "no")))
  }
  build(1, NULL)
}

build_tree_scroll_svg <- function(tree) {
  nodes <- list(); edges <- list(); leaf_i <- 0
  rec <- function(node, depth) {
    kids <- node$children
    if (length(kids) == 0) {
      y <- leaf_i
      leaf_i <<- leaf_i + 1
      ids <- integer(0)
    } else {
      ky <- numeric(length(kids)); ids <- integer(length(kids))
      for (k in seq_along(kids)) {
        r <- rec(kids[[k]], depth + 1)
        ky[k] <- r$y; ids[k] <- r$id
      }
      y <- mean(ky)
    }
    id <- length(nodes) + 1L
    nodes[[id]] <<- list(label = node$label,
                         sub = if (is.null(node$sub)) "" else node$sub,
                         depth = depth, y = y, leaf = length(kids) == 0)
    for (k in seq_along(kids)) {
      edges[[length(edges) + 1L]] <<- list(from = id, to = ids[k],
                                           label = if (is.null(kids[[k]]$edge)) "" else kids[[k]]$edge)
    }
    list(y = y, id = id)
  }
  rec(tree, 0)
  
  nw <- 108; nh <- 38; gx <- 138; gy <- 50; pad <- 10
  max_d <- max(vapply(nodes, function(n) n$depth, numeric(1)))
  y_max <- max(vapply(nodes, function(n) n$y, numeric(1)))
  W <- 2 * pad + max_d * gx + nw
  H <- 2 * pad + y_max * gy + nh
  nx <- function(n) pad + n$depth * gx
  ny <- function(n) pad + n$y * gy
  
  edge_svg <- vapply(edges, function(e) {
    a <- nodes[[e$from]]; b <- nodes[[e$to]]
    x1 <- nx(a) + nw; y1 <- ny(a) + nh / 2
    x2 <- nx(b);      y2 <- ny(b) + nh / 2
    xm <- (x1 + x2) / 2
    sprintf('<path d="M %.1f %.1f C %.1f %.1f %.1f %.1f %.1f %.1f" fill="none" stroke="#350b1d" stroke-width="1.4" /><text x="%.1f" y="%.1f" text-anchor="end" font-size="8" fill="#350b1d">%s</text>',
            x1, y1, xm, y1, xm, y2, x2, y2, x2 - 3, y2 - 4, esc_xml(e$label))
  }, character(1))
  
  node_svg <- vapply(nodes, function(n) {
    x <- nx(n); y <- ny(n)
    if (n$leaf) {
      st <- leaf_style(n$label)
      sprintf('<rect x="%.1f" y="%.1f" width="%g" height="%g" rx="9" fill="%s" stroke="#350b1d" stroke-width="1.2" /><text x="%.1f" y="%.1f" text-anchor="middle" font-size="11" font-weight="700" fill="%s">%s</text><text x="%.1f" y="%.1f" text-anchor="middle" font-size="8.5" fill="%s">%s</text>',
              x, y, nw, nh, st[1], x + nw / 2, y + 15, st[2], esc_xml(n$label),
              x + nw / 2, y + 28, st[2], esc_xml(n$sub))
    } else {
      sprintf('<rect x="%.1f" y="%.1f" width="%g" height="%g" rx="9" fill="#fff1ea" stroke="#350b1d" stroke-width="1.4" /><text x="%.1f" y="%.1f" text-anchor="middle" font-size="10" font-weight="700" fill="#2c0f26">%s</text>',
              x, y, nw, nh, x + nw / 2, y + nh / 2 + 4, esc_xml(n$label))
    }
  }, character(1))
  
  sprintf('<svg class="ch tree-svg" width="%g" height="%g" viewBox="0 0 %g %g" xmlns="http://www.w3.org/2000/svg">%s%s</svg>',
          W, H, W, H, paste(edge_svg, collapse = ""), paste(node_svg, collapse = ""))
}

cm_html <- function(cm) {
  cls <- colnames(cm)
  head <- paste0("<tr><th></th>", paste0("<th>", esc_xml(cls), "</th>", collapse = ""), "</tr>")
  rows <- vapply(seq_len(nrow(cm)), function(i) {
    cells <- vapply(seq_len(ncol(cm)), function(j) {
      sprintf('<td class="%s">%d</td>', if (i == j) "hit" else "", as.integer(cm[i, j]))
    }, character(1))
    paste0("<tr><th>", esc_xml(rownames(cm)[i]), "</th>", paste(cells, collapse = ""), "</tr>")
  }, character(1))
  paste0('<table class="cm">', head, paste(rows, collapse = ""), "</table>")
}

apr_df <- apriori_rules[order(-apriori_rules$Lift), c("Rule", "Support", "Confidence", "Lift")]
apr_df$Rule       <- gsub(",", ", ", apr_df$Rule, fixed = TRUE)
apr_df$Support    <- formatC(apr_df$Support, format = "f", digits = 2)
apr_df$Confidence <- formatC(apr_df$Confidence, format = "f", digits = 2)
apr_df$Lift       <- formatC(apr_df$Lift, format = "f", digits = 2)
apr_cols_json <- chr_json(c("Rule", "Supp.", "Conf.", "Lift"))
apr_rows_json <- df_rows_json(apr_df)
apr_sub <- if (nrow(apriori_rules) > 0) {
  sprintf("min support 5%% &middot; min confidence 60%% &middot; lift &gt; 1 &middot; %d rules &middot; click a header to sort",
          nrow(apriori_rules))
} else paste0("Rules could not be computed: ",
              esc_xml(if (is.null(algo_errors$apriori)) "no rule passed the filters" else algo_errors$apriori))

tree_nested <- if (!is.null(tree_res)) {
  tryCatch(tree_from_rpart(tree_res$model), error = function(e) {
    algo_errors$tree <<- paste("drawing the tree failed:", conditionMessage(e))
    message("!! Decision tree drawing skipped: ", conditionMessage(e)); NULL })
} else NULL
tree_svg_html <- if (!is.null(tree_nested)) {
  build_tree_scroll_svg(tree_nested)
} else {
  paste0('<div class="algo-missing">The decision tree could not be computed:<br /><b>',
         esc_xml(if (is.null(algo_errors$tree)) "unknown error" else algo_errors$tree), '</b></div>')
}
cm_block_html <- if (!is.null(tree_res)) {
  paste0('<div class="cm-wrap"><div class="cm-title">Confusion matrix (test set) <span>accuracy ',
         sprintf("%.1f%%", tree_res$accuracy * 100), '</span></div>', cm_html(tree_res$cm),
         '<div class="cm-note">Recall per class: ',
         paste(sprintf("%s %.0f%%", names(tree_res$recall), 100 * tree_res$recall), collapse = " &middot; "),
         '</div></div>')
} else ""
tree_sub <- if (!is.null(tree_res)) {
  paste0("Predicts Price_Class (Low / Medium / High) without Price &middot; uses ",
         esc_xml(paste(tree_res$vars, collapse = ", ")))
} else "Predicts Price_Class without using Price"

team_html <- paste(vapply(unique(team$Role), function(rl) {
  m <- team[team$Role == rl, ]
  people <- paste0(vapply(seq_len(nrow(m)), function(i) {
    sprintf('<div class="who"><span class="nm">%s</span><span class="sid">%s</span></div>',
            esc_xml(m$Name[i]), esc_xml(m$Id[i]))
  }, character(1)), collapse = "")
  sprintf('          <div class="duty"><div class="role">%s</div>%s</div>', esc_xml(rl), people)
}, character(1)), collapse = "\n")

set.seed(21)
credits_clip <- torn_polygon(760, 552, r = 46, step = 6, amp = 2.4)

css_code <- r"---(

@import url('https://fonts.googleapis.com/css2?family=Crimson+Text:wght@400;600;700&display=swap');
@import url('https://fonts.googleapis.com/css2?family=Agrave+Pro&display=swap');

@import url('https://fonts.googleapis.com/css2?family=Inter:wght@400;500&family=Playfair+Display:wght@400;700&family=Ubuntu+Mono:wght@400;700&family=Iosevka+Charon+Mono:wght@400;500;700&family=IM+Fell+English:ital@0;1&family=Pinyon+Script&family=Special+Elite&display=swap');

:root {
    --mono: "Ubuntu Mono", "Space Mono", monospace;
  --nav: "Iosevka Charon Mono", "Ubuntu Mono", monospace;
  --serif: "Playfair Display", Georgia, serif;
  --brand: "Crimson Text", Georgia, serif;
  --corner: "Agrave Pro", "Segoe Print", "Bradley Hand", cursive;
  --sans: "Inter", Arial, sans-serif;
  --plum-deep: #350b1d;
  --sidebar: #350b1d;
  --peach: #f0b49a;
  --page-base: #fbf4ee;
  --swirl-left: 218px;             --swirl-w: 152px;
  --swirl-h: 195px;
  --shadow-pink: 0 7px 4px -2px rgba(128,92,122,.55), 0 10px 14px -4px rgba(53,11,29,.28);
}

* { box-sizing: border-box; margin: 0; padding: 0; }
html, body { width: 100%; height: 100%; overflow: hidden; background: #1c1c1c; }
a { text-decoration: none; color: inherit; }

.stage {
  position: absolute; left: 0; top: 0;
  width: 1177px; height: 737px;
  transform-origin: 0 0;
  overflow: hidden;
  background: var(--page-base);
}
.bg { position: absolute; inset: 0; background: var(--page-base); z-index: 0; }
.bg::before {
  content: ""; position: absolute; inset: 0;
  background: url("background.jpg") center / cover no-repeat;
  opacity: 0.4;
}

.sidebar {
  position: absolute; left: 0; top: 0; width: 226px; height: 737px;
  background: var(--sidebar); z-index: 2; overflow: hidden;
}
.swirl {
  position: absolute; left: var(--swirl-left); bottom: 0;
  width: var(--swirl-w); height: var(--swirl-h);
  object-fit: contain; object-position: left bottom;
  z-index: 3; pointer-events: none;
}
.fiber { position: absolute; left: 0; top: 0; width: 234px; height: 737px; background: #f7efe7; z-index: 1; }
.hline { position: absolute; height: 1px; background: rgba(246,239,245,.75); }
.h1 { left: 13px; top: 10px; width: 128px; }
.h2 { left: 64px; top: 22px; width: 129px; }
.vline { position: absolute; left: 210px; width: 1px; background: rgba(246,239,245,.75); }
.v1 { top: 22px; height: 270px; }
.v2 { top: 305px; height: 127px; }
.v3 { top: 482px; height: 235px; }

.brand-name {
  position: absolute; left: 16px; top: 114px;
  font: 700 27px/28px var(--brand); letter-spacing: 5px; color: #f6c7a5;
}
.brand-sub {
  position: absolute; left: 14px; top: 142px;
  font: 400 13px/16px var(--sans); color: #9d8a98;
}

.nav-item {
  position: absolute; left: 8px; width: 196px; height: 40px;
  color: #f9eaec; border-radius: 6px;
  transition: transform .2s ease, background-color .2s ease;
}
.nav-item:hover { transform: translateX(4px); background: rgba(255,255,255,.07); }
.nav-item:active { transform: translateX(2px) scale(.98); }
.nav-icon { position: absolute; left: 7px; top: 2px; height: 17px; width: 18px; object-fit: contain; object-position: left center; }
.nav-item[data-section="about"] .nav-icon { left: 0; width: 26px; }
.nav-title { position: absolute; left: 27px; top: 0; font: 400 16.5px/20px var(--nav); white-space: nowrap; }
.nav-desc  { position: absolute; left: 40px; top: 19px; font: 400 8.5px/12px var(--sans); color: #9a8296; white-space: nowrap; }
.nav-item.active .nav-title { color: #fff; }

.tower { position: absolute; left: 0; bottom: -16px; height: 204px; width: auto; }

.hero-title {
  position: absolute; left: 252px; top: 198px; z-index: 2;
  font: 400 45px/57px var(--mono); color: var(--plum-deep); white-space: nowrap;
}
.hero-desc {
  position: absolute; left: 252px; top: 380px; z-index: 2;
  font: 400 19.6px/25px var(--mono); color: var(--plum-deep); white-space: nowrap;
}

.card {
  position: absolute; z-index: 2; border-radius: 48px;
  display: flex; flex-direction: column; justify-content: flex-end;
  padding: 0 0 30px 35px;
  box-shadow: var(--shadow-pink);
  transition: transform .22s ease, box-shadow .22s ease, filter .22s ease;
  cursor: pointer;
}
.card:hover {
  transform: translateY(-6px);
  filter: brightness(1.04);
  box-shadow: 0 13px 6px -2px rgba(128,92,122,.55), 0 20px 22px -4px rgba(53,11,29,.34);
}
.card:active { transform: translateY(0) scale(.985); }
.card-icon { height: 54px; width: auto; max-width: 70px; margin: 0 0 22px -5px; object-fit: contain; align-self: flex-start; }
.card-text h3 { font: 400 26px/30px var(--serif); margin-bottom: 2px; }
.card-text p  { font: 400 13px/16px var(--mono); }

.c1 { left: 623px; top: 77px;  width: 240px; height: 220px; background: rgba(241,218,191,.7); color: var(--plum-deep); }
.c2 { left: 895px; top: 72px;  width: 239px; height: 221px; background: rgba(53,11,29,.7);   color: #f0b49a; }
.c3 { left: 623px; top: 318px; width: 239px; height: 222px; background: rgba(113,77,78,.7);  color: #f0b49a; }
.c4 { left: 899px; top: 319px; width: 239px; height: 222px; background: rgba(246,224,182,.7); color: var(--plum-deep); }
.c2 { padding-left: 27px; }
.c2 .card-text h3 { font-size: 23px; }
.c2 .card-icon { margin-left: 0; }
.c5 { left: 623px; top: 562px; width: 511px; height: 123px; background: rgba(255,244,235,.7); color: var(--plum-deep);
      flex-direction: row; align-items: center; justify-content: flex-start; padding: 0 0 0 35px; }
.c5 .card-icon { position: absolute; right: 49px; top: 50%; transform: translateY(-50%); height: 43px; margin: 0; }
.c5 .card-text h3 { font-size: 26px; margin-bottom: 1px; }

.dash-icon { position: absolute; left: 259px; top: 31px; width: 72px; height: 72px; z-index: 2; object-fit: contain; }
.dash-title { position: absolute; left: 338px; top: 41px; z-index: 2; font: 400 27px/32px var(--serif); color: var(--plum-deep); }
.dash-sub   { position: absolute; left: 338px; top: 72px; z-index: 2; font: 400 13px/16px var(--mono); color: var(--plum-deep); }

.panel {
  position: absolute; z-index: 2; border-radius: 46px; overflow: hidden;
  box-shadow: var(--shadow-pink);
}
.p-ml    { left: 304px; top: 113px; width: 329px; height: 580px; background: rgba(215,182,145,.7);
           display: flex; flex-direction: column; padding: 14px 16px; }
.p-bar   { left: 664px; top: 113px; width: 239px; height: 231px; background: rgba(113,77,78,.7); }
.p-pie   { left: 918px; top: 113px; width: 240px; height: 231px; background: rgba(255,244,235,.7); }
.p-table { left: 664px; top: 381px; width: 500px; height: 313px; background: rgba(53,11,29,.7);
           display: flex; flex-direction: column; padding: 20px 26px 18px; }

.ml-block { flex: 1; min-height: 0; display: flex; align-items: center; justify-content: center; }
.ml-divider { height: 1px; background: rgba(58,18,48,.25); margin: 0 18px; }
.ml-block > svg, .p-bar svg, .p-pie svg { width: 100%; height: 100%; display: block; }

.ch text { font-family: var(--mono); }
.ch .ttl { font-family: var(--serif); font-weight: 700; }
.dark-text text:not([fill])  { fill: #2c0f26; }
.light-text text:not([fill]) { fill: #fff1ea; }

.t-head { display: flex; align-items: baseline; justify-content: space-between; margin-bottom: 8px; color: #f6d9c8; }
.t-title { font: 700 16px/20px var(--serif); color: #f0b49a; }
.t-info { font: 400 11.5px/14px var(--mono); opacity: .85; }
.t-tools { display: flex; gap: 8px; align-items: center; margin-bottom: 8px; }
.t-search {
  flex: 1; height: 24px; border-radius: 12px; border: 1px solid rgba(240,180,154,.5);
  background: rgba(255,241,234,.1); color: #fff1ea; padding: 0 12px; outline: none;
  font: 400 12px var(--mono);
}
.t-search::placeholder { color: rgba(246,217,200,.6); }
.t-btn {
  height: 24px; min-width: 26px; padding: 0 9px; border-radius: 12px; cursor: pointer;
  border: 1px solid rgba(240,180,154,.5); background: rgba(240,180,154,.15); color: #f6d9c8;
  font: 400 12px var(--mono); transition: background .15s ease;
}
.t-btn:hover:not(:disabled) { background: rgba(240,180,154,.35); }
.t-btn:disabled { opacity: .35; cursor: default; }
.t-scroll {
  flex: 1; min-height: 0; overflow: auto; border-radius: 14px;
  background: rgba(20,4,16,.28);
  scrollbar-width: thin; scrollbar-color: #f0b49a transparent;
}
.dash-table { width: 100%; border-collapse: collapse; font: 400 12px var(--mono); color: #f6dfd2; }
.dash-table th {
  position: sticky; top: 0; background: #2a0b21; color: #f0b49a; text-align: left;
  padding: 7px 10px; font-weight: 700; white-space: nowrap;
}
.dash-table td { padding: 5px 10px; white-space: nowrap; border-bottom: 1px solid rgba(240,180,154,.12); }
.dash-table tbody tr:nth-child(even) { background: rgba(240,180,154,.07); }
.dash-table tbody tr:hover { background: rgba(240,180,154,.2); }
)---"

set.seed(7)
edge_y <- seq(0, DESIGN_H, by = 3)
rough <- function(n, lo, hi) {
  x <- runif(n, lo, hi)
  rip <- sample(n, max(1, n %/% 14))
  x[rip] <- x[rip] - runif(length(rip), 2, 4)
  x
}
edge_x  <- 216 + rough(length(edge_y), 0, 6)
fiber_x <- edge_x + runif(length(edge_y), 2.5, 6.5)
poly <- function(xs, ys, bottom_x = 0)
  paste0("polygon(0px 0px, ", paste0(round(xs, 1), "px ", ys, "px", collapse = ", "), ", 0px ", DESIGN_H, "px)")
css_code <- paste0(css_code, "\n.sidebar { clip-path: ", poly(edge_x, edge_y), "; }\n",
                   ".fiber { clip-path: ", poly(fiber_x, edge_y), "; filter: drop-shadow(0 0 2px rgba(60,20,40,.35)); }\n")

css_pages <- r"---(

.pg-icon  { position: absolute; z-index: 2; width: auto; object-fit: contain; object-position: left center; }
.pg-title { position: absolute; z-index: 2; font: 400 27px/32px var(--serif); color: var(--plum-deep); white-space: nowrap; }
.pg-sub   { position: absolute; z-index: 2; font: 400 13px/17px var(--mono); color: var(--plum-deep); white-space: nowrap; }

.dash-table th { cursor: pointer; user-select: none; }
.dash-table th:hover { color: #fff1ea; }
.dash-table td.na { color: #ff9fb5; font-style: italic; }
.dash-table tr.flag-dup { background: rgba(214,120,150,.30) !important; }
.dash-table tr.flag-na  { background: rgba(240,180,154,.26) !important; }
.dash-table tr.flag-out { background: rgba(248,227,176,.24) !important; }
.bar { position: relative; height: 16px; min-width: 70px; border-radius: 8px; background: rgba(240,180,154,.12); overflow: hidden; }
.bar i { position: absolute; left: 0; top: 0; bottom: 0; background: rgba(240,180,154,.55); border-radius: 8px; }
.bar span { position: relative; padding-left: 8px; line-height: 16px; font-size: 11px; }

.p-db { left: 286px; top: 126px; width: 863px; height: 555px; background: rgba(53,11,29,.7);
        display: flex; flex-direction: column; padding: 26px 34px 22px; }
.db-status { font: 400 11.5px/16px var(--mono); color: #f6d9c8; margin-bottom: 8px; min-height: 16px; }
.chip { display: inline-block; width: 9px; height: 9px; border-radius: 50%; margin: 0 5px 0 12px; vertical-align: -1px; }
.chip.dup { background: #d67896; } .chip.na { background: #f0b49a; } .chip.out { background: #f8e3b0; }

.clean-btn {
  position: absolute; left: 981px; top: 34px; width: 145px; height: 65px; z-index: 2;
  border: 0; border-radius: 33px; background: rgba(255,244,235,.7); color: var(--plum-deep);
  font: 400 30px/1 var(--serif); cursor: pointer; box-shadow: var(--shadow-pink);
  transition: transform .2s ease, box-shadow .2s ease, filter .2s ease;
}
.clean-btn:hover { transform: translateY(-4px); filter: brightness(1.05);
  box-shadow: 0 13px 6px -2px rgba(128,92,122,.55), 0 20px 22px -4px rgba(53,11,29,.34); }
.clean-btn:active { transform: translateY(0) scale(.97); }
.clean-btn.busy { animation: pulse .5s ease-in-out infinite alternate; font-size: 22px; }
@keyframes pulse { from { filter: brightness(1); } to { filter: brightness(.88); } }

.p-tree { left: 299px; top: 120px; width: 393px; height: 560px; background: rgba(215,182,145,.7);
          display: flex; flex-direction: column; padding: 22px 12px 18px; color: var(--plum-deep); }

.p-apr  { left: 726px; top: 120px; width: 393px; height: 560px; background: rgba(53,11,29,.7);
          display: flex; flex-direction: column; padding: 24px 20px 20px; }
.box-title { font: 700 17px/22px var(--serif); }
.box-sub   { font: 400 10.5px/14px var(--mono); margin: 2px 0 8px; opacity: .85; }
.p-tree .box-title { color: var(--plum-deep); }
.p-apr  .box-title { color: #f0b49a; }
.p-apr  .box-sub   { color: #f6d9c8; }

.legend { display: flex; gap: 12px; font: 400 10px/14px var(--mono); margin-bottom: 8px; }
.legend .chip { margin: 0 4px 0 0; border: 1px solid #350b1d; }
.tree-scroll { flex: 1; min-height: 0; overflow: auto; border-radius: 16px; background: rgba(255,241,234,.38);
               scrollbar-width: thin; scrollbar-color: #a56b7e transparent; }
.tree-svg { display: block; }
.tree-svg text { font-family: var(--mono); }
.cm-wrap { margin-top: 10px; }
.cm-title { font: 700 12px/16px var(--serif); margin-bottom: 4px; display: flex; justify-content: space-between; }
.cm-title span { font: 400 10.5px/16px var(--mono); }
.cm { width: 100%; border-collapse: collapse; font: 400 10.5px/1 var(--mono); text-align: center; }
.cm th, .cm td { padding: 4px 3px; border: 1px solid rgba(53,11,29,.25); }
.cm th { background: rgba(53,11,29,.12); font-weight: 700; }
.cm-note { font: 400 10px/14px var(--mono); margin-top: 5px; }
.cm td.hit { background: rgba(53,11,29,.82); color: #f0b49a; font-weight: 700; }
.p-apr .dash-table { font-size: 11px; }
.p-apr .dash-table td:first-child { white-space: normal; min-width: 150px; }

.p-about { left: 301px; top: 121px; width: 822px; height: 557px; background: rgba(215,182,145,.7); color: var(--plum-deep); }
.about-text { position: absolute; left: 44px; top: 34px; right: 44px; bottom: 26px; overflow: hidden;
              font: 400 14.5px/1.4 var(--mono); }
.about-text::before { content: ""; float: right; width: 0; height: 189px; }
.about-spacer { float: right; clear: right; width: 231px; height: 308px; }
.about-text h3 { font: 400 1.85em/1.15 var(--serif); margin-bottom: 8px; }
.about-text h4 { font: 700 1.15em/1.3 var(--serif); margin: 10px 0 4px; }
.about-text p  { margin-bottom: 8px; }
.about-text ul { margin: 4px 0 8px 18px; }
.about-text li { margin-bottom: 5px; }
.about-text code { background: rgba(53,11,29,.12); padding: 0 4px; border-radius: 4px; font-family: var(--mono); }
.castle { position: absolute; right: 0; bottom: 22px; width: 255px; height: 300px;
          object-fit: contain; object-position: right bottom; pointer-events: none; }

.stars { position: absolute; left: 992px; top: 0; width: 170px; height: 232px; z-index: 3;
         object-fit: contain; object-position: top right; pointer-events: none; }
.cr-wrap { position: absolute; left: 310px; top: 117px; width: 760px; height: 552px; z-index: 2;
           filter: drop-shadow(0 6px 0 rgba(128,92,122,.55)) drop-shadow(0 12px 10px rgba(53,11,29,.22)); }
.cr-box { position: absolute; inset: 0; background: rgba(204,170,116,.7); overflow: hidden; }
.cr-box::before {              content: ""; position: absolute; inset: 0; pointer-events: none; mix-blend-mode: multiply; opacity: .55;
  background-image:
    url("data:image/svg+xml;utf8,<svg xmlns='http://www.w3.org/2000/svg' width='320' height='320'><filter id='n'><feTurbulence type='fractalNoise' baseFrequency='.85' numOctaves='3' stitchTiles='stitch'/><feColorMatrix values='0 0 0 0 .30  0 0 0 0 .18  0 0 0 0 .12  0 0 0 .75 0'/></filter><rect width='100%25' height='100%25' filter='url(%23n)'/></svg>"),
    url("data:image/svg+xml;utf8,<svg xmlns='http://www.w3.org/2000/svg' width='600' height='600'><filter id='f'><feTurbulence type='fractalNoise' baseFrequency='.012 .35' numOctaves='2' seed='4'/><feColorMatrix values='0 0 0 0 .35  0 0 0 0 .22  0 0 0 0 .16  0 0 0 .5 0'/></filter><rect width='100%25' height='100%25' filter='url(%23f)'/></svg>");
}
.cr-box::after {               content: ""; position: absolute; inset: 0; pointer-events: none; z-index: 1; mix-blend-mode: multiply;
  background:
    radial-gradient(ellipse at 50% 45%, rgba(0,0,0,0) 52%, rgba(120,72,28,.36) 100%),
    radial-gradient(circle at 14% 82%, rgba(140,90,40,.22), rgba(0,0,0,0) 22%),
    radial-gradient(circle at 88% 14%, rgba(140,90,40,.20), rgba(0,0,0,0) 20%),
    linear-gradient(90deg, rgba(0,0,0,0) 49.5%, rgba(110,70,30,.16) 50%, rgba(0,0,0,0) 50.6%);
}
.cr-inner { position: absolute; left: 48px; right: 48px; top: 34px; bottom: 30px; overflow: auto; z-index: 2;
            scrollbar-width: thin; scrollbar-color: #8a5a30 transparent; color: #3a2312; text-align: center; }
.letter .hello { font: 400 38px/44px "Pinyon Script", "IM Fell English", Georgia, serif; color: #4a2a14; }
.letter .lead  { font: italic 400 15px/21px "IM Fell English", Georgia, serif; margin: 2px auto 10px; max-width: 520px; }
.letter .orn   { font-size: 15px; letter-spacing: 10px; color: #8a5a30; margin: 0 0 12px; }
.duties { column-count: 2; column-gap: 44px; text-align: center; }
.duty { break-inside: avoid; margin-bottom: 18px; }
.duty .role { font: italic 400 15px/20px "IM Fell English", Georgia, serif; color: #7a3b22; margin-bottom: 4px;
              border-bottom: 1px solid rgba(90,50,20,.35); display: inline-block; padding: 0 6px 2px; }
.who { margin-top: 5px; }
.who .nm  { display: block; font: 400 20px/24px "IM Fell English", Georgia, serif; color: #2e1a0c; }
.who .sid { display: block; font: 400 11.5px/15px "Special Elite", "Ubuntu Mono", monospace; color: #6b4a2a; letter-spacing: 1px; }
.letter .sign { margin-top: 4px; font: italic 400 15px/20px "IM Fell English", Georgia, serif; }
.letter .sign b { display: block; font: 400 28px/34px "Pinyon Script", "IM Fell English", Georgia, serif; font-weight: 400; color: #4a2a14; }

.p-ml .ml-block.col { flex-direction: column; align-items: stretch; justify-content: flex-start; }
.p-ml .mini-title { font: 700 13px/18px var(--serif); color: var(--plum-deep); text-align: center; margin-bottom: 6px; }
.p-ml .tree-scroll { flex: 1; min-height: 0; }
.tree-wrap { position: relative; flex: 1; min-height: 0; }
.tree-wrap > .tree-scroll { position: absolute; inset: 0; cursor: grab; touch-action: none; }
.tree-wrap > .tree-scroll.grab { cursor: grabbing; user-select: none; }
.tree-zoom { position: absolute; right: 10px; top: 8px; z-index: 2; display: flex; gap: 4px; }
.tree-zoom button { min-width: 24px; height: 22px; padding: 0 7px; border-radius: 11px; cursor: pointer;
  border: 1px solid rgba(53,11,29,.45); background: rgba(255,244,235,.85); color: #350b1d; font: 400 12px/1 var(--mono); }
.tree-zoom button:hover { background: #fff4eb; }
.p-apr .dash-table td:first-child { overflow-wrap: anywhere; }
.algo-missing { padding: 26px 18px; font: 400 12px/18px var(--mono); text-align: center; color: var(--plum-deep); }

.stage > *:not(.bg):not(.sidebar):not(.fiber):not(.swirl) { animation: pgIn .5s cubic-bezier(.2,.7,.2,1) backwards; }
.stage.leaving > *:not(.bg):not(.sidebar):not(.fiber):not(.swirl) { opacity: 0 !important; transform: translateY(6px); transition: opacity .25s ease, transform .25s ease; }
@keyframes pgIn { from { opacity: 0; transform: translateY(10px); } to { opacity: 1; transform: none; } }
.bg::before, .nav-item, .nav-title { transition-timing-function: ease; }
@media (prefers-reduced-motion: reduce) { .stage > * { animation: none !important; } }

.brand-word { font-family: var(--brand); font-weight: 700; font-size: 1.12em; letter-spacing: 6px; }

.aurea-mark { position: absolute; right: 16px; bottom: 9px; z-index: 6; pointer-events: none;
              font: 400 11px/1 var(--corner); letter-spacing: 1.5px; color: rgba(53,11,29,.78); }
)---"
css_code <- paste0(css_code, css_pages)

head_html <- function(title) paste0(
  '<!DOCTYPE html>
<html lang="en">
<head>
  <meta charset="UTF-8" />
  <meta name="viewport" content="width=device-width, initial-scale=1.0" />
  <title>', title, '</title>
  <link rel="stylesheet" href="styles.css" />
</head>')

scale_js <- r"---(
  (function () {
    var W = 1177, H = 737, stage = document.getElementById("stage");
    function fit() {
      var s = Math.min(window.innerWidth / W, window.innerHeight / H);
      stage.style.transform = "translate(" + ((window.innerWidth - W * s) / 2) + "px," +
                              ((window.innerHeight - H * s) / 2) + "px) scale(" + s + ")";
    }
    window.addEventListener("resize", fit); fit();
    var leaving = false;
    document.querySelectorAll("a[href]").forEach(function (a) {
      var h = a.getAttribute("href");
      if (!h || h.charAt(0) === "#") return;
      a.addEventListener("click", function (e) {
        if (e.ctrlKey || e.metaKey || e.shiftKey || e.button !== 0) return;
        e.preventDefault();
        if (leaving) return;
        leaving = true;
        stage.classList.add("leaving");
        setTimeout(function () { window.location.href = h; }, 260);
      });
    });
    window.addEventListener("pageshow", function () { leaving = false; stage.classList.remove("leaving"); });
    document.querySelectorAll('a[href="#"]').forEach(function (a) {
      a.addEventListener("click", function (e) { e.preventDefault(); });
    });
  })();
)---"

hero_stats <- sprintf("%s house sales described by<br />%d attributes", format(nrow(properties), big.mark = ","), ncol(properties))

index_html <- paste0(
  head_html("AUREA - Real Estate Analytics"), '
<body>
<div class="stage" id="stage">
  <div class="bg"></div>
', sidebar_html("overview"), '

  <h2 class="hero-title">Real Estate<br />Analytics with<br /><span class="brand-word">AUREA</span></h2>
  <p class="hero-desc">Don&rsquo;t buy a random house across<br />the street.<br />Use real, clean and organized data<br />', hero_stats, '</p>

', cards_html, '
</div>
<script>', scale_js, '</script>
</body>
</html>')

table_lib_js <- r"---(
  function makeTable(o) {
    function $(id) { return document.getElementById(id); }
    var head = $(o.head), body = $(o.body), info = $(o.info), prev = $(o.prev),
        next = $(o.next), q = $(o.q), scroll = $(o.scroll);
    var PAGE = o.page || 50, BAR = (o.bar === undefined ? -1 : o.bar);
    var rows = [], flags = null, idx = [], page = 0, sortCol = -1, sortDir = 1, maxBar = 1;
    function esc(s) { return String(s).replace(/&/g, "&amp;").replace(/</g, "&lt;").replace(/>/g, "&gt;"); }
    function num(s) { var n = parseFloat(String(s).replace(/[$,%]/g, "")); return isNaN(n) ? null : n; }
    function buildHead() {
      head.innerHTML = "<tr>" + o.cols.map(function (c, i) {
        var arrow = i === sortCol ? (sortDir > 0 ? " ▲" : " ▼") : "";
        return '<th data-i="' + i + '">' + esc(c) + arrow + "</th>";
      }).join("") + "</tr>";
      Array.prototype.forEach.call(head.querySelectorAll("th"), function (th) {
        th.onclick = function () {
          var i = parseInt(th.getAttribute("data-i"), 10);
          if (sortCol === i) sortDir = -sortDir; else { sortCol = i; sortDir = 1; }
          sortIdx(); page = 0; buildHead(); render();
        };
      });
    }
    function sortIdx() {
      if (sortCol < 0) return;
      idx.sort(function (a, b) {
        var x = rows[a][sortCol], y = rows[b][sortCol];
        if (x === "NA" && y !== "NA") return 1;
        if (y === "NA" && x !== "NA") return -1;
        var nx = num(x), ny = num(y);
        if (nx !== null && ny !== null) return (nx - ny) * sortDir;
        return String(x).localeCompare(String(y)) * sortDir;
      });
    }
    function filterIdx() {
      var t = q ? q.value.trim().toLowerCase() : "";
      idx = [];
      for (var i = 0; i < rows.length; i++) {
        if (!t || rows[i].join(" ").toLowerCase().indexOf(t) !== -1) idx.push(i);
      }
      sortIdx();
    }
    function render() {
      var pages = Math.max(1, Math.ceil(idx.length / PAGE));
      if (page > pages - 1) page = pages - 1;
      var start = page * PAGE, end = Math.min(idx.length, start + PAGE), html = [];
      for (var k = start; k < end; k++) {
        var i = idx[k], r = rows[i], f = flags ? flags[i] : "";
        var tds = r.map(function (c, ci) {
          if (c === "NA") return '<td class="na">NA</td>';
          if (ci === BAR) {
            var v = num(c) || 0;
            return '<td><div class="bar"><i style="width:' + Math.max(4, v / maxBar * 100) + '%"></i><span>' + esc(c) + "</span></div></td>";
          }
          return "<td>" + esc(c) + "</td>";
        }).join("");
        html.push("<tr" + (f ? ' class="flag-' + f + '"' : "") + ">" + tds + "</tr>");
      }
      body.innerHTML = html.join("");
      info.textContent = idx.length.toLocaleString() + " rows · page " + (page + 1) + "/" + pages;
      prev.disabled = page === 0; next.disabled = page >= pages - 1;
      scroll.scrollTop = 0;
    }
    function set(r, f) {
      rows = r; flags = f || null; maxBar = 1; page = 0;
      if (BAR >= 0) rows.forEach(function (row) { var v = num(row[BAR]); if (v !== null && v > maxBar) maxBar = v; });
      filterIdx(); render();
    }
    prev.onclick = function () { page--; render(); };
    next.onclick = function () { page++; render(); };
    if (q) q.addEventListener("input", function () { page = 0; filterIdx(); render(); });
    buildHead();
    return { set: set };
  }
)---"

tree_js <- r"---(
  (function () {
    document.querySelectorAll(".tree-scroll").forEach(function (box) {
      var svg = box.querySelector("svg.tree-svg");
      if (!svg) return;
      var W = parseFloat(svg.getAttribute("width")), H = parseFloat(svg.getAttribute("height"));
      var wrap = document.createElement("div"); wrap.className = "tree-wrap";
      box.parentNode.insertBefore(wrap, box); wrap.appendChild(box);
      var bar = document.createElement("div"); bar.className = "tree-zoom";
      bar.innerHTML = '<button type="button" data-z="out" title="Zoom out">&minus;</button>' +
                      '<button type="button" data-z="fit" title="Reset view">fit</button>' +
                      '<button type="button" data-z="in" title="Zoom in">+</button>';
      wrap.appendChild(bar);
      var s = 1;
      function apply() { svg.style.width = (W * s) + "px"; svg.style.height = (H * s) + "px"; }
      function reset() {
        s = Math.max(0.6, Math.min(1, (box.clientWidth - 8) / W)); apply();
        box.scrollLeft = 0; box.scrollTop = Math.max(0, (H * s - box.clientHeight) / 2);
      }
      function zoom(f) {
        var cx = (box.scrollLeft + box.clientWidth / 2) / s, cy = (box.scrollTop + box.clientHeight / 2) / s;
        s = Math.max(0.3, Math.min(1.8, s * f)); apply();
        box.scrollLeft = cx * s - box.clientWidth / 2; box.scrollTop = cy * s - box.clientHeight / 2;
      }
      bar.addEventListener("click", function (e) {
        var z = e.target.getAttribute && e.target.getAttribute("data-z");
        if (z === "in") zoom(1.25); else if (z === "out") zoom(0.8); else if (z === "fit") reset();
      });
      var drag = null;
      box.addEventListener("pointerdown", function (e) {
        if (e.button !== 0) return;
        var k = box.getBoundingClientRect().width / box.offsetWidth || 1;
        drag = { x: e.clientX, y: e.clientY, l: box.scrollLeft, t: box.scrollTop, k: k };
        box.setPointerCapture(e.pointerId); box.classList.add("grab");
      });
      box.addEventListener("pointermove", function (e) {
        if (!drag) return;
        box.scrollLeft = drag.l - (e.clientX - drag.x) / drag.k;
        box.scrollTop = drag.t - (e.clientY - drag.y) / drag.k;
      });
      function end() { drag = null; box.classList.remove("grab"); }
      box.addEventListener("pointerup", end); box.addEventListener("pointercancel", end);
      reset();
    });
  })();
)---"

table_js <- r"---(
  (function () {
    var t = makeTable({ head: "t-head", body: "t-body", info: "t-info", prev: "t-prev", next: "t-next",
                        q: "t-q", scroll: "t-scroll", cols: {{cols}}, page: {{page}} });
    t.set({{rows}});
  })();
)---"
dash_disp <- head(fmt_display(properties), max_table_rows)
table_js <- fill(table_js, cols = df_cols_json(dash_disp), rows = df_rows_json(dash_disp), page = table_page_size)

dashboard_html <- paste0(
  head_html("Dashboard - AUREA"), '
<body>
<div class="stage" id="stage">
  <div class="bg"></div>
', sidebar_html("dashboard"), '

  <img class="dash-icon" src="dashboardpurple.png" alt="" />
  <h2 class="dash-title">Dashboard</h2>
  <p class="dash-sub">Everything at one glance</p>

  <section class="panel p-ml">
    <div class="ml-block col"><div class="mini-title">Decision Tree: Price Class</div><div class="tree-scroll">', tree_svg_html, '</div></div>
    <div class="ml-divider"></div>
    <div class="ml-block">', build_apriori_svg(apriori_rules), '</div>
  </section>

  <section class="panel p-bar">', viz_img("dash_scatter.png", "Price vs Living Area"), '</section>
  <section class="panel p-pie">', viz_img("dash_hist.png", "Price Distribution"), '</section>

  <section class="panel p-table">
    <div class="t-head"><span class="t-title">Cleaned Property Data</span><span class="t-info" id="t-info"></span></div>
    <div class="t-tools">
      <input class="t-search" id="t-q" type="text" placeholder="Search..." />
      <button class="t-btn" id="t-prev">&lsaquo;</button>
      <button class="t-btn" id="t-next">&rsaquo;</button>
    </div>
    <div class="t-scroll" id="t-scroll">
      <table class="dash-table"><thead id="t-head"></thead><tbody id="t-body"></tbody></table>
    </div>
  </section>
</div>
<script>', scale_js, table_lib_js, table_js, tree_js, '</script>
</body>
</html>')

db_raw   <- head(fmt_display(raw_properties), max_table_rows)
db_flags <- head(clean_result$flags, max_table_rows)
db_clean <- head(fmt_display(clean_result$data), max_table_rows)
db_log <- sprintf("Removed %d duplicate rows, %d rows with missing values and %d invalid bedroom/bathroom rows &middot; %d price outliers kept (real sales) &middot; %d &rarr; %d rows",
                  clean_result$n_dup, clean_result$n_na, clean_result$n_bad, clean_result$n_price_out,
                  clean_result$n_in, clean_result$n_out)

db_js <- r"---(
  (function () {
    var COLS = {{cols}}, RAW = {{raw}}, FLAGS = {{flags}}, CLEAN = {{clean}};
    var LOG = "{{log}}";
    var LEGEND = '<span class="chip dup"></span>duplicate<span class="chip na"></span>missing value<span class="chip out"></span>invalid bedrooms/bathrooms';
    var t = makeTable({ head: "d-head", body: "d-body", info: "d-info", prev: "d-prev", next: "d-next",
                        q: "d-q", scroll: "d-scroll", cols: COLS, page: {{page}} });
    var btn = document.getElementById("clean-btn"), title = document.getElementById("d-title"),
        status = document.getElementById("d-status"), cleaned = false, busy = false;
    function showRaw() {
      t.set(RAW, FLAGS); cleaned = false;
      title.textContent = "Raw dataset"; status.innerHTML = LEGEND; btn.textContent = "Clean";
    }
    function showClean() {
      t.set(CLEAN, null); cleaned = true;
      title.textContent = "Cleaned dataset"; status.innerHTML = LOG; btn.textContent = "Reset";
    }
    btn.addEventListener("click", function () {
      if (busy) return;
      if (cleaned) { showRaw(); return; }
      busy = true; btn.classList.add("busy"); btn.textContent = "Cleaning...";
      setTimeout(function () { showClean(); btn.classList.remove("busy"); busy = false; }, 650);
    });
    showRaw();
  })();
)---"
db_js <- fill(db_js,
              cols = df_cols_json(db_raw), raw = df_rows_json(db_raw), flags = chr_json(db_flags),
              clean = df_rows_json(db_clean), log = db_log, page = table_page_size)

database_html <- paste0(
  head_html("Database - AUREA"), '
<body>
<div class="stage" id="stage">
  <div class="bg"></div>
', sidebar_html("database"), '
', page_header("database.png", "Database", "All your data in one place<br />Easy to clean",
               259, 34, 64, 325, 34, 66), '

  <button class="clean-btn" id="clean-btn" type="button">Clean</button>

  <section class="panel p-db">
    <div class="t-head"><span class="t-title" id="d-title">Raw dataset</span><span class="t-info" id="d-info"></span></div>
    <div class="db-status" id="d-status"></div>
    <div class="t-tools">
      <input class="t-search" id="d-q" type="text" placeholder="Search..." />
      <button class="t-btn" id="d-prev">&lsaquo;</button>
      <button class="t-btn" id="d-next">&rsaquo;</button>
    </div>
    <div class="t-scroll" id="d-scroll">
      <table class="dash-table"><thead id="d-head"></thead><tbody id="d-body"></tbody></table>
    </div>
  </section>
</div>
<script>', scale_js, table_lib_js, db_js, '</script>
</body>
</html>')

ml_js <- r"---(
  (function () {
    var t = makeTable({ head: "a-head", body: "a-body", info: "a-info", prev: "a-prev", next: "a-next",
                        q: "a-q", scroll: "a-scroll", cols: {{cols}}, page: 25, bar: 3 });
    t.set({{rows}});
  })();
)---"
ml_js <- fill(ml_js, cols = apr_cols_json, rows = apr_rows_json)

legend_html <- paste0(vapply(names(leaf_colors), function(nm) {
  sprintf('<span><i class="chip" style="background:%s"></i>%s</span>', leaf_colors[[nm]][1], nm)
}, character(1)), collapse = "")

ml_html <- paste0(
  head_html("Machine Learning - AUREA"), '
<body>
<div class="stage" id="stage">
  <div class="bg"></div>
', sidebar_html("machine-learning"), '
', page_header("machine.png", "Machine learning", "Check our algorithms and<br />decision tree",
               250, 25, 63, 321, 24, 54), '

  <section class="panel p-tree">
    <div class="box-title">Decision Tree</div>
    <div class="box-sub">', tree_sub, '</div>
    <div class="legend">', legend_html, '</div>
    <div class="tree-scroll">', tree_svg_html, '</div>
    ', cm_block_html, '

  </section>

  <section class="panel p-apr">
    <div class="box-title">Apriori Association Rules</div>
    <div class="box-sub">', apr_sub, '</div>
    <div class="t-head"><span></span><span class="t-info" id="a-info"></span></div>
    <div class="t-tools">
      <input class="t-search" id="a-q" type="text" placeholder="Search rules..." />
      <button class="t-btn" id="a-prev">&lsaquo;</button>
      <button class="t-btn" id="a-next">&rsaquo;</button>
    </div>
    <div class="t-scroll" id="a-scroll">
      <table class="dash-table"><thead id="a-head"></thead><tbody id="a-body"></tbody></table>
    </div>
  </section>
</div>
<script>', scale_js, table_lib_js, ml_js, tree_js, '</script>
</body>
</html>')

about_body <- r"---(
      <div class="about-spacer"></div>
      <h3>House Price Analysis</h3>
      <p>Explore how property features, living space, condition, and construction age shape residential home prices. Built in R using RStudio, with the pages generated as HTML, CSS and JavaScript, this interactive app brings together data exploration, cleaning insights, visual trends, and two analytical models&mdash;Apriori Association Rules and Decision Tree Classification&mdash;in one place.</p>
      <h4>What You Can Explore Here</h4>
      <ul>
        <li><strong>Data &amp; Cleaning:</strong> Inspect the house sales dataset, see how missing or duplicate records and outliers are handled, and check how the data is prepared before modeling.</li>
        <li><strong>Visualizations:</strong> View key charts comparing home prices across price brackets, bedrooms, condition ratings, living area, numerical correlations, and construction periods.</li>
        <li><strong>Apriori &amp; Association Rules:</strong> Discover property feature combinations linked to low, medium, and high price tiers using support, confidence, and lift.</li>
        <li><strong>Decision Tree:</strong> See how a classification model predicts <code>Price_Class</code> (Low, Medium, High) without using <code>Price</code> as an input, along with accuracy, confusion matrix results, and key decision splits.</li>
      </ul>
      <p>Use the search boxes, sortable table headers and the Clean button across the tabs to explore the data and inspect the results.</p>
)---"

about_js <- r"---(
  (function () {
    var el = document.getElementById("about-text");
    function fit() {
      var fs = 14.5;
      el.style.fontSize = fs + "px";
      while (el.scrollHeight > el.clientHeight + 1 && fs > 9) { fs -= 0.25; el.style.fontSize = fs + "px"; }
    }
    fit();
    if (document.fonts && document.fonts.ready) document.fonts.ready.then(fit);
    window.addEventListener("load", fit);
  })();
)---"

about_html <- paste0(
  head_html("About - AUREA"), '
<body>
<div class="stage" id="stage">
  <div class="bg"></div>
', sidebar_html("about"), '
', page_header("about.png", "About", "Project summary and research questions",
               251, 33, 56, 361, 36, 72), '

  <section class="panel p-about">
    <div class="about-text" id="about-text">', about_body, '</div>
    <img class="castle" src="castle.png" alt="" />
  </section>
</div>
<script>', scale_js, about_js, '</script>
</body>
</html>')

credits_html <- paste0(
  head_html("Credits - AUREA"), '
<body>
<div class="stage" id="stage">
  <div class="bg"></div>
', sidebar_html("credits"), '
', page_header("credits.png", "Credits", "Meet our team members",
               258, 25, 65, 330, 32, 63), '

  <img class="stars" src="stars.png" alt="" />
  <div class="cr-wrap">
    <div class="cr-box" style="clip-path: ', credits_clip, '">
      <div class="cr-inner">
        <div class="letter">
          <div class="hello">Dear reader,</div>
          <div class="lead">This project was made possible by the hands and minds of these people.</div>
          <div class="orn">&#10086; &#10086; &#10086;</div>
          <div class="duties">
', team_html, '
          </div>
          <div class="sign">With gratitude,<b>The Project Team</b></div>
        </div>
      </div>
    </div>
  </div>
</div>
<script>', scale_js, '</script>
</body>
</html>')

viz_css <- r"---(
.plot-img { width: 100%; height: 100%; object-fit: contain; display: block; padding: 6px; }

.viz-scroll { position: absolute; left: 259px; top: 112px; width: 905px; height: 594px; z-index: 2;
              overflow-y: auto; overflow-x: hidden; padding: 6px 16px 34px 10px;
              scrollbar-width: thin; scrollbar-color: #a56b7e transparent; }
.viz-grid { display: grid; grid-template-columns: 1fr 1fr; gap: 26px; }
.viz-box { border-radius: 44px; box-shadow: var(--shadow-pink); height: 330px; padding: 18px;
           display: flex; align-items: center; justify-content: center; overflow: hidden; }
.viz-box.wide { grid-column: 1 / -1; height: 420px; }
.viz-box.tall { height: 520px; }
.viz-img { max-width: 100%; max-height: 100%; object-fit: contain; display: block; }
.vb-light { background: rgba(255,244,235,.7); }
.vb-sand  { background: rgba(241,218,191,.7); }
.vb-dark  { background: rgba(53,11,29,.7); }
.vb-mauve { background: rgba(113,77,78,.7); }
)---"
css_code <- paste0(css_code, viz_css)

viz_html <- paste0(
  head_html("Visualization - AUREA"), '
<body>
<div class="stage" id="stage">
  <div class="bg"></div>
', sidebar_html("visualization"), '
', page_header("visuals.png", "Visuals", "Simple charts are easier to read",
               251, 30, 66, 328, 38, 70), '

  <div class="viz-scroll">
    <div class="viz-grid">
      <section class="viz-box vb-light wide tall">', viz_img("viz_corr.png", "Correlation heatmap"), '</section>
      <section class="viz-box vb-sand wide">', viz_img("viz_period.png", "Construction period vs price"), '</section>
      <section class="viz-box vb-light">', viz_img("viz_hist.png", "Price distribution"), '</section>
      <section class="viz-box vb-sand">', viz_img("viz_bedroom.png", "Price by bedrooms"), '</section>
      <section class="viz-box vb-dark">', viz_img("viz_condition.png", "Price by condition"), '</section>
      <section class="viz-box vb-mauve">', viz_img("viz_living.png", "Price vs living area"), '</section>
    </div>
  </div>
</div>
<script>', scale_js, '</script>
</body>
</html>')

add_corner <- function(html) sub("</div>\n<script>", '<div class="aurea-mark">AUREA</div>\n</div>\n<script>', html, fixed = TRUE)

writeLines(use_assets(css_code), "styles.css", useBytes = TRUE)
writeLines(use_assets(add_corner(index_html)), "index.html", useBytes = TRUE)
writeLines(use_assets(add_corner(dashboard_html)), "dashboard.html", useBytes = TRUE)
writeLines(use_assets(add_corner(database_html)), "database.html", useBytes = TRUE)
writeLines(use_assets(add_corner(viz_html)), "visualization.html", useBytes = TRUE)
writeLines(use_assets(add_corner(ml_html)), "machine-learning.html", useBytes = TRUE)
writeLines(use_assets(add_corner(about_html)), "about.html", useBytes = TRUE)
writeLines(use_assets(add_corner(credits_html)), "credits.html", useBytes = TRUE)

message("Done. Files written to: ", getwd())
if (interactive()) utils::browseURL(normalizePath("index.html"))
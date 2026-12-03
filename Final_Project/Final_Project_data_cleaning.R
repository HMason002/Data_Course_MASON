# ==========================================
# FINAL PROJECT: ZEBRAFISH ESSENTIAL OIL DATA
# Research Question:
# How does mastic essential oil supplementation
# influence immune-related gene expression?
# ==========================================


# 1. Load packages
library(tidyverse)


# 2. Download GEO datasets

options(download.file.method = "libcurl")

# GEO gene expression data
url <- "https://ftp.ncbi.nlm.nih.gov/geo/series/GSE74nnn/GSE74098/matrix/GSE74098_series_matrix.txt.gz"

download.file(
  url,
  destfile = "GSE74098_series_matrix.txt.gz",
  method = "libcurl",
  mode = "wb"
)


# GEO gene annotation data
url_gpl <- "https://ftp.ncbi.nlm.nih.gov/geo/platforms/GPL16nnn/GPL16933/soft/GPL16933_family.soft.gz"

download.file(
  url_gpl,
  destfile = "GPL16933_family.soft.gz",
  method = "libcurl",
  mode = "wb"
)
list.files()

# 3. Import GEO gene expression data

gse_data <- read.delim(
  gzfile("GSE74098_series_matrix.txt.gz"),
  comment.char = "!",
  check.names = FALSE
)

# Examine the dataset
dim(gse_data)
head(gse_data)

# 4. Examine gene annotation data

# Read the annotation file
platform_lines <- readLines(
  gzfile("GPL16933_family.soft.gz"))

# Find the beginning and end of the annotation table
grep("platform_table_begin", platform_lines)
grep("platform_table_end", platform_lines)


# 5. Import gene annotation table

platform_data <- read.delim(
  text = platform_lines[484:75696],
  sep = "\t",
  header = TRUE,
  quote = "",
  check.names = FALSE
)

# Examine annotation data
dim(platform_data)
head(platform_data)
names(platform_data)


# 6. Check gene ID matches

# Count matching gene identifiers
sum(gse_data$ID_REF %in% platform_data$ID)

# Check for duplicate identifiers
sum(duplicated(gse_data$ID_REF))
sum(duplicated(platform_data$ID))

# Combine gene expression data with platform annotations
combined_data <- merge(
  gse_data,
  platform_data,
  by.x = "ID_REF",
  by.y = "ID"
)

# Check the new dataset
dim(combined_data)
head(combined_data)

# Extract gene symbols from gene_assignment
combined_data$gene_symbol <- stringr::str_extract(
  combined_data$gene_assignment,
  "(?<= // ).*?(?= // )"
)

# Remove entries that don't have an assigned gene symbol
combined_data$gene_symbol[
  combined_data$gene_symbol == "---"
] <- NA

# Check the results
head(combined_data$gene_symbol, 15)

# Count missing gene symbols
sum(is.na(combined_data$gene_symbol))

# Count unique gene symbols
n_distinct(combined_data$gene_symbol, na.rm = TRUE)

# Look at 10 probes without gene symbols
combined_data %>%
  filter(is.na(gene_symbol)) %>%
  select(ID_REF, gene_assignment) %>%
  head(10)

# Count probes with missing gene symbols
sum(is.na(combined_data$gene_symbol))

# Count repeated gene symbols
sum(duplicated(combined_data$gene_symbol[!is.na(combined_data$gene_symbol)]))

# Create sample information
sample_info <- data.frame(
  sample = colnames(gse_data)[-1],
  treatment = c(
    "Control", "Control", "Control",
    "Mastic", "Mastic", "Mastic"
  )
)

# View sample information
sample_info

# Count samples in each treatment group
table(sample_info$treatment)

# Select only the six expression columns
expression_data <- gse_data %>%
  select(-ID_REF)

# Summary of expression values
summary(as.matrix(expression_data))

# Minimum and maximum expression values
range(as.matrix(expression_data), na.rm = TRUE)

# Convert expression data into long format
expression_long <- expression_data %>%
  pivot_longer(
    cols = everything(),
    names_to = "sample",
    values_to = "expression"
  )

# Plot expression distributions
ggplot(expression_long, aes(x = sample, y = expression)) +
  geom_boxplot(fill = "lightgreen") +
  labs(
    title = "Gene Expression Distribution Across Samples",
    x = "Sample",
    y = "Expression Level"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Calculate correlations between samples
sample_correlations <- cor(expression_data)

# View correlation matrix
round(sample_correlations, 3)

# Convert correlation matrix into a data frame
correlation_data <- as.data.frame(
  as.table(sample_correlations)
)

# Create correlation heatmap
ggplot(correlation_data, aes(Var1, Var2, fill = Freq)) +
  geom_tile() +
  geom_text(aes(label = round(Freq, 2))) +
  scale_fill_gradient(
    low = "purple",
    high = "green",
    limits = c(0, 1)
  ) +
  labs(
    title = "Correlation Between Zebrafish Samples",
    x = "Sample",
    y = "Sample",
    fill = "Correlation"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Convert expression data into a numeric matrix
expression_matrix <- as.matrix(expression_data)

# Make sure values are numeric
storage.mode(expression_matrix) <- "numeric"

# Assign probe IDs as row names
rownames(expression_matrix) <- gse_data$ID_REF

# Check dimensions
dim(expression_matrix)

# Check sample names
colnames(expression_matrix)

# Install Bioconductor package manager
install.packages("BiocManager")

# Install limma
BiocManager::install("limma")

library(limma)

# Set Control as the reference group
sample_info$treatment <- factor(
  sample_info$treatment,
  levels = c("Control", "Mastic")
)

# Create design matrix
design <- model.matrix(~ treatment, data = sample_info)

# View design matrix
design

# Confirm sample order matches the design
stopifnot(identical(colnames(expression_matrix), sample_info$sample))

# Fit a linear model for each microarray feature
fit <- lmFit(expression_matrix, design)

# Apply empirical Bayes moderation
fit <- eBayes(fit)

# Extract differential expression results
de_results <- topTable(
  fit,
  coef = "treatmentMastic",
  number = Inf,
  adjust.method = "BH"
)

# View results
head(de_results)

# Check dimensions
dim(de_results)

# Convert probe IDs from row names into a column
de_results <- de_results %>%
  rownames_to_column("ID_REF") %>%
  mutate(ID_REF = as.numeric(ID_REF))

# Add gene annotations to statistical results
de_annotated <- de_results %>%
  left_join(
    combined_data %>%
      select(ID_REF, gene_symbol, GO_biological_process),
    by = "ID_REF"
  )

# View the top 10 results
de_annotated %>%
  select(ID_REF, gene_symbol, logFC, P.Value, adj.P.Val) %>%
  head(10)

# Total significant features
sum(de_annotated$adj.P.Val < 0.05)

# Significantly upregulated features
sum(de_annotated$adj.P.Val < 0.05 &
      de_annotated$logFC > 0)

# Significantly downregulated features
sum(de_annotated$adj.P.Val < 0.05 &
      de_annotated$logFC < 0)

# Categorize differential expression results
de_annotated <- de_annotated %>%
  mutate(
    Regulation = case_when(
      adj.P.Val < 0.05 & logFC > 0 ~ "Upregulated",
      adj.P.Val < 0.05 & logFC < 0 ~ "Downregulated",
      TRUE ~ "Not Significant"
    )
  )

# Volcano plot
ggplot(de_annotated, aes(
  x = logFC,
  y = -log10(adj.P.Val),
  color = Regulation
)) +
  geom_point(alpha = 0.5, size = 1.5) +
  geom_hline(
    yintercept = -log10(0.05),
    linetype = "dashed"
  ) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  scale_color_manual(values = c(
    "Upregulated" = "forestgreen",
    "Downregulated" = "purple",
    "Not Significant" = "grey70"
  )) +
  labs(
    title = "Differential Gene Expression in Zebrafish",
    subtitle = "Mastic Essential Oil vs. Control",
    x = "Log2 Fold Change",
    y = "-Log10 Adjusted P-value",
    color = "Regulation"
  ) +
  theme_minimal()

# Identify features with immune-related GO annotations
immune_features <- de_annotated %>%
  filter(
    !is.na(GO_biological_process),
    str_detect(
      GO_biological_process,
      regex(
        "immune|inflamm|defen[cs]e|interferon|cytokine|leukocyte|macrophage|neutrophil",
        ignore_case = TRUE
      )
    )
  )

# Count immune-related microarray features
nrow(immune_features)

# Count unique annotated genes
n_distinct(immune_features$gene_symbol, na.rm = TRUE)

# View top immune-related features
immune_features %>%
  arrange(P.Value) %>%
  select(
    ID_REF,
    gene_symbol,
    logFC,
    P.Value,
    adj.P.Val
  ) %>%
  head(10)

# Identify the immune-related rows in our expression matrix
immune_index <- which(
  rownames(expression_matrix) %in%
    as.character(immune_features$ID_REF)
)

# Confirm the number of matching features
length(immune_index)

# Test immune-related features as a group
immune_camera <- camera(
  expression_matrix,
  index = list(Immune_related = immune_index),
  design = design,
  contrast = 2
)

# View results
immune_camera

# Categorize features for comparison
immune_plot_data <- de_annotated %>%
  mutate(
    Group = if_else(
      as.character(ID_REF) %in%
        as.character(immune_features$ID_REF),
      "Immune-related",
      "Other features"
    )
  )

# Summarize expression changes
immune_plot_data %>%
  group_by(Group) %>%
  summarize(
    Features = n(),
    Median_logFC = median(logFC),
    Percent_down = round(mean(logFC < 0) * 100, 1)
  )


# Compare expression changes between groups
ggplot(
  immune_plot_data,
  aes(x = Group, y = logFC, fill = Group)
) +
  geom_boxplot(outlier.alpha = 0.2) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed"
  ) +
  scale_fill_manual(values = c(
    "Immune-related" = "forestgreen",
    "Other features" = "grey70"
  )) +
  labs(
    title = "Expression Changes in Immune-Related Features",
    subtitle = "Mastic Essential Oil vs. Control",
    x = NULL,
    y = "Log2 Fold Change"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

# Select the top 10 immune-related features
top_immune <- immune_features %>%
  arrange(P.Value) %>%
  slice_head(n = 10) %>%
  mutate(
    Gene = paste0(gene_symbol, " (", ID_REF, ")")
  )

# Create a horizontal bar graph
ggplot(top_immune, aes(
  x = reorder(Gene, logFC),
  y = logFC,
  fill = logFC < 0
)) +
  geom_col() +
  coord_flip() +
  geom_hline(yintercept = 0, linetype = "dashed") +
  scale_fill_manual(
    values = c("TRUE" = "steelblue", "FALSE" = "orange"),
    guide = "none"
  ) +
  labs(
    title = "Expression Changes in Immune-Related Genes",
    subtitle = "Top 10 features ranked by unadjusted p-value",
    x = NULL,
    y = "Log2 Fold Change"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "none")

# Extract GO identifiers from biological process annotations
go_annotations <- combined_data %>%
  select(ID_REF, GO_biological_process) %>%
  mutate(
    GO_ID = str_extract_all(
      GO_biological_process,
      "GO:[0-9]{7}"
    )
  ) %>%
  select(ID_REF, GO_ID) %>%
  unnest(GO_ID) %>%
  distinct(ID_REF, GO_ID)

# Preview the results
head(go_annotations)

# Count unique GO biological processes
n_distinct(go_annotations$GO_ID)

# Count features with GO annotations
n_distinct(go_annotations$ID_REF)

# Select immune-related genes of interest
selected_genes <- c("b2m", "fas", "cd74a", "stat1b")

# Find matching microarray features
selected_immune_data <- combined_data %>%
  filter(gene_symbol %in% selected_genes) %>%
  select(ID_REF, gene_symbol, all_of(sample_info$sample))

# Check our selected genes
selected_immune_data %>%
  select(ID_REF, gene_symbol)

# Convert selected gene expression data into long format
selected_immune_long <- selected_immune_data %>%
  pivot_longer(
    cols = all_of(sample_info$sample),
    names_to = "sample",
    values_to = "expression"
  ) %>%
  left_join(sample_info, by = "sample") %>%
  mutate(
    Feature = paste0(gene_symbol, " (", ID_REF, ")")
  )

# Check the data
head(selected_immune_long)

ggplot(
  selected_immune_long,
  aes(x = treatment, y = expression, color = treatment)
) +
  # Individual sample measurements
  geom_point(
    aes(shape = "Individual sample"),
    position = position_jitter(width = 0.08),
    size = 2.5
  ) +
  
  # Mean expression for each treatment
  stat_summary(
    aes(shape = "Group mean"),
    fun = mean,
    geom = "point",
    size = 4,
    color = "black"
  ) +
  
  facet_wrap(~Feature, scales = "free_y") +
  
  # Treatment colors
  scale_color_manual(
    name = "Treatment",
    values = c(
      "Control" = "steelblue",
      "Mastic" = "forestgreen"
    )
  ) +
  
  # Symbol shapes
  scale_shape_manual(
    name = "Symbol",
    values = c(
      "Individual sample" = 16,
      "Group mean" = 18
    ),
    breaks = c("Individual sample", "Group mean")
  ) +
  
  labs(
    title = "Expression of Selected Immune-Related Genes",
    subtitle = "Control vs. Mastic Essential Oil Supplementation",
    x = "Treatment",
    y = "Normalized Gene Expression"
  ) +
  
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    legend.box = "horizontal"
  )


top_genes <- combined_data %>%
  filter(!is.na(gene_symbol)) %>%
  mutate(
    Control = rowMeans(
      across(all_of(
        sample_info$sample[sample_info$treatment == "Control"]
      ))
    ),
    Mastic = rowMeans(
      across(all_of(
        sample_info$sample[sample_info$treatment == "Mastic"]
      ))
    )
  ) %>%
  
  # Average multiple features associated with the same gene
  group_by(gene_symbol) %>%
  summarize(
    Control = mean(Control),
    Mastic = mean(Mastic),
    .groups = "drop"
  ) %>%
  
  # Calculate expression difference
  mutate(
    expression_difference = Mastic - Control
  ) %>%
  
  # Select the 10 largest increases and 10 largest decreases
  top_genes <- bind_rows(
    top_genes %>%
      slice_max(
        order_by = expression_difference,
        n = 10,
        with_ties = FALSE
      ),
    top_genes %>%
      slice_min(
        order_by = expression_difference,
        n = 10,
        with_ties = FALSE
      )
  )

top_genes <- combined_data %>%
  filter(!is.na(gene_symbol)) %>%
  mutate(
    Control = rowMeans(
      across(all_of(
        sample_info$sample[sample_info$treatment == "Control"]
      ))
    ),
    Mastic = rowMeans(
      across(all_of(
        sample_info$sample[sample_info$treatment == "Mastic"]
      ))
    )
  ) %>%
  
  # Average multiple features associated with the same gene
  group_by(gene_symbol) %>%
  summarize(
    Control = mean(Control),
    Mastic = mean(Mastic),
    .groups = "drop"
  ) %>%
  
  # Calculate expression difference
  mutate(
    expression_difference = Mastic - Control
  ) %>%
  
  # Select the 10 largest increases and 10 largest decreases
  top_genes <- bind_rows(
    top_genes %>%
      slice_max(
        order_by = expression_difference,
        n = 10,
        with_ties = FALSE
      ),
    top_genes %>%
      slice_min(
        order_by = expression_difference,
        n = 10,
        with_ties = FALSE
      )
  )

# Create graph
ggplot(top_genes,
       aes(x = reorder(gene_symbol, expression_difference),
           y = expression_difference,
           fill = expression_difference > 0)) +
  geom_col() +
  coord_flip() +
  geom_hline(yintercept = 0) +
  scale_fill_manual(
    values = c("TRUE" = "darkgreen", "FALSE" = "purple"),
    guide = "none"
  ) +
  labs(
    title = "Largest Gene Expression Differences in Zebrafish",
    subtitle = "Mastic Essential Oil Group Compared with Control",
    x = "Gene",
    y = "Mean Expression Difference (Mastic - Control)"
  ) +
  theme_minimal(base_size = 12)





































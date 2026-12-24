#!/usr/bin/env Rscript
# Blog build script for Jason Timm's website
# Renders R Markdown posts and generates index

library(rmarkdown)
library(knitr)
library(yaml)

# Function to automatically generate post list and update index.Rmd
generate_post_list <- function() {
  posts_dir <- "content/posts"
  if (!dir.exists(posts_dir)) {
    stop("Posts directory does not exist: ", posts_dir)
  }
  
  # Get all R Markdown files in the posts directory
  rmd_files <- list.files(
    posts_dir,
    pattern = "\\.Rmd$",
    full.names = TRUE
  )
  
  # Extract metadata from each post
  post_data <- list()
  for (rmd_file in rmd_files) {
    tryCatch({
      # Read the YAML front matter
      lines <- readLines(rmd_file)
      yaml_start <- which(lines == "---")[1]
      yaml_end <- which(lines == "---")[2]
      
      if (!is.na(yaml_start) && !is.na(yaml_end) && yaml_end > yaml_start) {
        yaml_content <- paste(lines[(yaml_start + 1):(yaml_end - 1)], collapse = "\n")
        metadata <- yaml::yaml.load(yaml_content)
        
        # Extract title and date
        title <- metadata$title
        date <- metadata$date
        
        if (!is.null(title) && !is.null(date)) {
          # Generate HTML filename with posts/ prefix for organized structure
          file_prefix <- tools::file_path_sans_ext(basename(rmd_file))
          html_file <- paste0("posts/", file_prefix, ".html")
          
          post_data[[length(post_data) + 1]] <- list(
            date = date,
            title = title,
            html_file = html_file,
            sort_date = as.Date(date)
          )
        }
      }
    }, error = function(e) {
      warning("Could not parse metadata from: ", rmd_file, " - ", e$message)
    })
  }
  
  # Sort posts by date (newest first)
  if (length(post_data) > 0) {
    post_data <- post_data[order(sapply(post_data, function(x) x$sort_date), decreasing = TRUE)]
  }
  
  # Generate the post list markdown
  post_list_md <- "<p class=\"section-label\">Posts</p>\n"
  for (post in post_data) {
    post_list_md <- paste0(
      post_list_md,
      format(as.Date(post$date), "%Y-%m-%d"), ": [", post$title, "](", post$html_file, ")\n\n"
    )
  }

  # Add Projects section
  post_list_md <- paste0(post_list_md, "---\n\n<p class=\"section-label\">Projects</p>\n\n[NM Election Explorer](projects/nm-election-maps.html) — interactive precinct-level map of New Mexico election results\n\n[Keep running](projects/keep-running.html) — 2026 running log and dashboard\n\n[Lexical Norm Explorer](projects/lexis-explorer.html) — browse and compare lexical norms across English words\n\n")

  # Add last updated timestamp (italic)
  post_list_md <- paste0(post_list_md, "*Last updated: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "*")
  
  return(post_list_md)
}

# Generate a static RSS 2.0 feed from index.html, including only selected entry types.
generate_rss_feed <- function(
  index_path = "index.html",
  feed_path = "feed.xml",
  include_types = c("analysis", "workflow", "tutorial"),
  base_url = "https://jtimm.net/",
  limit = 20
) {
  if (!file.exists(index_path)) {
    stop("Index file does not exist: ", index_path)
  }

  xml_escape <- function(x) {
    x <- gsub("&", "&amp;", x, fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    x <- gsub(">", "&gt;", x, fixed = TRUE)
    x <- gsub('"', "&quot;", x, fixed = TRUE)
    x
  }

  squish <- function(x) {
    trimws(gsub("\\s+", " ", x))
  }

  doc <- xml2::read_html(index_path)
  entries <- xml2::xml_find_all(doc, "//section[contains(@class, 'entries')]//article[contains(@class, 'entry')]")

  posts <- list()
  for (entry in entries) {
    entry_type <- tolower(trimws(xml2::xml_attr(entry, "data-type")))
    if (is.na(entry_type) || !(entry_type %in% include_types)) next

    title_node <- xml2::xml_find_first(entry, ".//a[contains(@class, 'entry-title')]")
    date_node <- xml2::xml_find_first(entry, ".//span[contains(@class, 'entry-date')]")
    desc_node <- xml2::xml_find_first(entry, ".//p[contains(@class, 'entry-description')]")

    title <- squish(xml2::xml_text(title_node))
    href <- trimws(xml2::xml_attr(title_node, "href"))
    date_str <- squish(xml2::xml_text(date_node))
    description <- squish(xml2::xml_text(desc_node))

    if (!nzchar(title) || is.na(href) || !nzchar(href) || !nzchar(date_str)) next
    pub_date <- suppressWarnings(as.Date(date_str))
    if (is.na(pub_date)) next
    if (!nzchar(description)) description <- title

    url <- if (grepl("^https?://", href)) href else paste0(sub("/+$", "", base_url), "/", sub("^/+", "", href))

    posts[[length(posts) + 1]] <- list(
      title = title,
      date = pub_date,
      category = entry_type,
      description = description,
      url = url
    )
  }

  if (!length(posts)) return(invisible(NULL))
  posts <- posts[order(as.Date(sapply(posts, function(x) as.character(x$date))), decreasing = TRUE)]
  posts <- head(posts, limit)

  items <- vapply(posts, function(post) paste0(
    "    <item>\n",
    "      <title>", xml_escape(post$title), "</title>\n",
    "      <link>", xml_escape(post$url), "</link>\n",
    "      <guid isPermaLink=\"true\">", xml_escape(post$url), "</guid>\n",
    "      <pubDate>", format(post$date, "%a, %d %b %Y 00:00:00 GMT"), "</pubDate>\n",
    "      <category>", xml_escape(post$category), "</category>\n",
    "      <description>", xml_escape(post$description), "</description>\n",
    "    </item>"
  ), character(1))

  feed <- c(
    '<?xml version="1.0" encoding="UTF-8"?>',
    '<rss version="2.0" xmlns:atom="http://www.w3.org/2005/Atom">',
    '  <channel>',
    '    <title>Jason Timm</title>',
    '    <link>https://jtimm.net/</link>',
    '    <atom:link href="https://jtimm.net/feed.xml" rel="self" type="application/rss+xml" />',
    '    <description>Notes and applied work in data science, NLP, LLMs, and American politics.</description>',
    '    <language>en-us</language>',
    paste0('    <lastBuildDate>', format(as.POSIXct(Sys.time(), tz = "GMT"), "%a, %d %b %Y %H:%M:%S GMT"), '</lastBuildDate>'),
    items,
    '  </channel>',
    '</rss>'
  )
  writeLines(feed, feed_path, useBytes = TRUE)
  cat("Generated RSS feed: ", feed_path, " (", length(posts), " items)\n", sep = "")
}

# Function to update index.Rmd with new post list
update_index_rmd <- function() {
  index_rmd_path <- "content/pages/index.Rmd"
  if (!file.exists(index_rmd_path)) {
    stop("index.Rmd does not exist at: ", index_rmd_path)
  }
  
  # Read the current index.Rmd
  lines <- readLines(index_rmd_path)
  
  # Find the YAML front matter
  yaml_start <- which(lines == "---")[1]
  yaml_end <- which(lines == "---")[2]
  
  if (is.na(yaml_start) || is.na(yaml_end) || yaml_end <= yaml_start) {
    stop("Could not find YAML front matter in index.Rmd")
  }
  
  # Extract YAML front matter
  yaml_content <- paste(lines[1:yaml_end], collapse = "\n")
  
  # Find the start of the Posts section to preserve content in between
  posts_section_start <- which(grepl("^<p class=\"section-label\">Posts</p>", lines))
  
  if (length(posts_section_start) > 0) {
    # Extract content between YAML and Posts section
    content_between <- lines[(yaml_end + 1):(posts_section_start - 1)]
    # Remove leading and trailing empty lines
    while (length(content_between) > 0 && grepl("^\\s*$", content_between[1])) {
      content_between <- content_between[-1]
    }
    while (length(content_between) > 0 && grepl("^\\s*$", content_between[length(content_between)])) {
      content_between <- content_between[-length(content_between)]
    }
    content_between_text <- paste(content_between, collapse = "\n")
  } else {
    content_between_text <- ""
  }
  
  # Generate new post list
  post_list_content <- generate_post_list()
  
  # Create new index.Rmd content
  if (nchar(content_between_text) > 0) {
    new_content <- paste0(yaml_content, "\n\n", content_between_text, "\n\n", post_list_content)
  } else {
    new_content <- paste0(yaml_content, "\n\n", post_list_content)
  }
  
  # Write back to index.Rmd
  writeLines(new_content, index_rmd_path)
  cat("Updated index.Rmd with current post list\n")
}

# Create custom output format with our template
custom_html_document <- function(toc = FALSE, toc_float = FALSE, theme = NULL, highlight = "pygments", css = NULL, template_type = "root", ...) {
  # Choose template based on output location
  if (template_type == "posts") {
    template_path <- normalizePath("assets/template-posts.html", mustWork = TRUE)
  } else {
    template_path <- normalizePath("assets/template.html", mustWork = TRUE)
  }
  rmarkdown::html_document(
    toc = toc,
    toc_float = toc_float,
    theme = if(is.null(theme)) "default" else theme,  # Code folding requires a theme
    highlight = highlight,
    css = css,
    template = template_path,
    code_folding = "none",
    code_download = FALSE,
    self_contained = TRUE,  # Embed all assets - no _files/ folders
    ...
  )
}

# Function to render individual R Markdown posts
render_rmd <- function(post_rmd, skip_if_not_modified_days = 7) {
  if (!file.exists(post_rmd)) {
    stop("File does not exist: ", post_rmd)
  }
  
  # Set knitr options to hide code by default (overrides any per-file settings)
  knitr::opts_chunk$set(echo = FALSE, cache = FALSE)
  
  file_prefix <- tools::file_path_sans_ext(basename(post_rmd))
  output_file <- file.path("posts", paste0(file_prefix, ".html"))
  
  # Check if file has been modified in the last N days
  file_mtime <- file.mtime(post_rmd)
  cutoff_date <- Sys.time() - (skip_if_not_modified_days * 24 * 60 * 60)
  
  # If file hasn't been modified recently, check if output exists and is newer
  if (file_mtime < cutoff_date) {
    if (file.exists(output_file)) {
      output_mtime <- file.mtime(output_file)
      # If output is newer than source, skip rendering
      if (output_mtime >= file_mtime) {
        cat("Skipping (not modified in last ", skip_if_not_modified_days, " days): ", post_rmd, "\n")
        return(invisible(NULL))
      }
    } else {
      # Source is old but output doesn't exist, render it
      cat("Output missing, rendering:", post_rmd, "\n")
    }
  }
  
  # CSS path - posts are in posts/ subdirectory, so CSS is ../assets/style.css
  css_path <- normalizePath("assets/style.css", mustWork = TRUE)
  
  # Render the R Markdown file
  cat("Processing:", post_rmd, "\n")
  
  # Ensure posts directory exists
  if (!dir.exists("posts")) {
    dir.create("posts", recursive = TRUE)
  }
  
  rmarkdown::render(
    post_rmd,
    output_format = custom_html_document(
      css = css_path,
      toc = FALSE,
      toc_float = FALSE,
      theme = NULL,
      highlight = "kate",
      template_type = "posts"  # Use posts template with ../ navigation
    ),
    output_file = paste0(file_prefix, ".html"),
    output_dir = "posts",  # Output to posts/ subdirectory
    knit_root_dir = getwd(),
    intermediates_dir = ".",
    clean = TRUE
  )
  
  cat("Rendering complete for:", post_rmd, "\n")
}

# Function to copy assets (no longer needed, assets stay in root)
# Keeping function for potential future use but making it a no-op
copy_assets <- function() {
  # Assets stay in root directory - no copying needed
  # This function kept for compatibility but does nothing
  cat("Assets remain in root directory (no copying needed).\n")
}

# Main build process
args <- commandArgs(trailingOnly = TRUE)
if ("--feed-only" %in% args) {
  generate_rss_feed()
  quit(save = "no", status = 0)
}

cat("Starting blog build process...\n")

# Step 0: Copy assets to site directory
copy_assets()

# Step 1: Update index.Rmd with current post list
cat("Updating post list in index.Rmd...\n")
update_index_rmd()

# Step 1b: Generate the RSS feed
generate_rss_feed()

# Step 2: Get all R Markdown files in content/posts and render them
posts_dir <- "content/posts"
if (dir.exists(posts_dir)) {
  rmd_files <- list.files(
    posts_dir,
    pattern = "\\.Rmd$",
    full.names = TRUE
  )
  
  # Render each post
  for (rmd_file in rmd_files) {
    render_rmd(rmd_file)
  }
}

# Step 3: Render the index page
index_rmd_path <- "content/pages/index.Rmd"
if (file.exists(index_rmd_path)) {
  cat("Processing: index.Rmd\n")
  
  # CSS path for index (in root, so assets/style.css)
  css_file <- normalizePath("assets/style.css", mustWork = TRUE)
  
  rmarkdown::render(
    index_rmd_path,
    output_format = custom_html_document(
      css = css_file,  # Absolute path for rendering
      toc = FALSE,
      toc_float = FALSE,
      theme = NULL,
      highlight = "kate"
    ),
    output_file = "index.html",
    output_dir = ".",  # Output to root
    knit_root_dir = getwd(),
    intermediates_dir = ".",
    clean = TRUE
  )
  cat("Index successfully generated in root directory.\n")
}

cat("Blog build complete! HTML files in root, sources organized in content/.\n")

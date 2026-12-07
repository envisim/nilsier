option_list = list(
  optparse::make_option(
    c("-p", "--package"),
    type = "character",
    default = ".",
    help = "Path to R-package",
    metavar = "FILE"
  ),
  optparse::make_option(
    c("-v", "--verbose"),
    action = "store_true",
    default = FALSE,
    help = "Enable verbose mode"
  )
);

# Parse arguments
opt_parser = optparse::OptionParser(option_list = option_list);
opt = optparse::parse_args(opt_parser);

today_date = Sys.Date()

rust_package = "rnilsier";
inst_dir = file.path(opt$p, "inst");
src_dir  = file.path(opt$p, "src");
rust_dir = file.path(src_dir, "rust");
manifest = file.path(rust_dir, "Cargo.toml");

## Vendor crates
vendor_crates = function() {
  # https://github.com/PRQL/prqlc-r

  if (opt$verbose) {
    cli::cli_alert_info("Generating vendor.tar.xz...");
  }

  vendor_file      = file.path(rust_dir, "vendor.tar.xz");
  ## vendor_toml_file = file.path(rust_dir, "vendor-config.toml");
  vendor_path      = file.path(rust_dir, "vendor");


  processx::run(
    "cargo",
    c(
      "vendor",
      "--manifest-path", manifest,
      vendor_path
    )
  );
  ## config_toml_content = processx::run(
  ##   "cargo",
  ##   c(
  ##     "vendor",
  ##     "--manifest-path", manifest,
  ##     vendor_path
  ##   )
  ## )$stdout

  ## brio::write_lines(config_toml_content, path = vendor_toml_file);

  processx::run(
    "tar",
    c(
      "-c",
      "-f", vendor_file,
      "--xz",
      "--sort=name",
      "--mtime=1970-01-01",
      "--owner=0",
      "--group=0",
      "--numeric-owner",
      "-C", vendor_path,
      "."
    ),
    env = c(XZ_OPT = "-9")
  )

  if (opt$verbose) {
    cli::cli_alert_success("vendor.tar.xz generated on {today_date}");
  }
}

vendor_authors = function() {
  if (opt$verbose) {
    cli::cli_alert_info("Generating AUTHORS file using Cargo metadata...");
  }

  metadata = processx::run(
    "cargo",
    c(
      "metadata",
      "--format-version", "1",
      "--manifest-path", manifest
    )
  )$stdout |>
    jsonlite::fromJSON();

  packages = metadata$packages;
  stopifnot(is.data.frame(packages));
  packages = subset(
    packages,
    sapply(packages$authors, length) > 0 & name != rust_package
  );
  authors = vapply(
    packages$authors,
    \(x) paste(sub(" <.*>", "", x), collapse = ", "),
    character(1)
  );
  lines = sprintf(
    "- %s %s: %s",
    packages$name,
    packages$version,
    authors
  );

  # Create if not already
  dir.create(inst_dir, showWarnings = FALSE);

  footer = sprintf("\n(This file was auto-generated from 'cargo metadata' on %s)", today_date);

  brio::write_lines(
    c("# Authors of vendored cargo crates", lines, footer),
    path = file.path(inst_dir, "AUTHORS.md")
  );

  if (opt$verbose) {
    cli::cli_alert_success("AUTHORS file updated on {today_date}");
  }
}

vendor_license_note = function() {
  if (opt$verbose) {
    cli::cli_alert_info("Generating LICENSE.note file using Cargo metadata...");
  }

  list_license = processx::run(
    "cargo",
    c(
      "license",
      "--authors",
      "--json",
      "--manifest-path", manifest
    )
  )$stdout |>
    jsonlite::parse_json();

  package_names = processx::run(
    "cargo",
    c(
      "metadata",
      "--no-deps",
      "--format-version", "1",
      "--manifest-path", manifest
    )
  )$stdout |>
    jsonlite::parse_json() |>
    purrr::pluck("packages") |>
    purrr::map_chr("name");

  .prep_authors = function(authors, package) {
    ifelse(!is.null(authors), authors, paste0(package, " authors")) |>
      stringi::stri_replace_all_regex(r"(\ <.+?>)", "") |>
      stringi::stri_replace_all_regex(r"(\|)", ", ")
  }

  separator <- "-------------------------------------------------------------"

  note_header <- paste0(
    "The following Rust crates are used or included in this package:\n",
    "\n",
    "\n",
    separator
  )

  note_body <- list_license |>
    purrr::discard(function(x) x$name %in% package_names) |>
    purrr::map_chr(
      function(x) {
        paste0(
          "\n",
          "Name:        ", x$name, "\n",
          "Version:     ", x$version, "\n",
          "Repository:  ", x$repository, "\n",
          "Authors:     ", .prep_authors(x$authors, x$name), "\n",
          "License:     ", x$license, "\n",
          "\n",
          separator
        )
      }
    );

  brio::write_lines(c(note_header, note_body), path = file.path(opt$p, "LICENSE.note"));

  if (opt$verbose) {
    cli::cli_alert_success("LICENSE.note file updated on {today_date}");
  }
}

vendor_crates();
vendor_authors();
vendor_license_note();

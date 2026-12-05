export LANG := "en_US.UTF-8"
export LC_ALL := "en_US.UTF-8"

alias fmt := format
alias doc := build
alias lint := check

# List all available recipes.
default:
    just --list

# Format all source files with `air` and `cargo fmt`.
format:
    @air format .
    @cargo fmt --manifest-path src/rust/Cargo.toml --all

    @echo "✅ All files formatted!"

# Run all checks: `air`, `jarl`, `spell_check()`, and `cargo clippy`.
check:
    @air format . --check
    @jarl check .
    @Rscript -e "devtools::spell_check()"
    @cargo clippy --manifest-path src/rust/Cargo.toml --all-targets --all-features -- -D warnings

    @echo "✅ All checks passed!"

# Clean the Rust build artifacts.
clean:
    cargo clean --manifest-path src/rust/Cargo.toml

# Build the package and check it as CRAN would.
pkg-check:
    Rscript -e 'devtools::check(document = FALSE, remote = TRUE, error_on = "warning")'

# Build the package.
build:
    cd src && cargo run --quiet --manifest-path rust/Cargo.toml --bin document
    Rscript -e "devtools::document()"
    @echo "✅ Package built successfully!"

# Run all tests in R and Rust.
test:
    @TESTTHAT_CPUS=4 Rscript -e "devtools::test(reporter = 'summary')"
    @cargo test --quiet --manifest-path src/rust/Cargo.toml
    @echo "🎉 All tests passed!"

# Render all documents and build the website.
site:
    Rscript tools/build-site.R
    @open docs/index.html || true

# Update the wordlist for spell checking.
update-wordlist:
    Rscript -e "spelling::update_wordlist(confirm = FALSE)"

# Generate the package icon.
icon:
    @Rscript "tools/icon.R"
    @echo "✅ Icon generated!"

# Vendor Rust crates for offline builds.
vendor:
    COPYFILE_DISABLE=1 Rscript -e "rextendr::vendor_crates()"
    @Rscript -e 'files <- utils::untar("src/rust/vendor.tar.xz", list = TRUE, tar = "internal"); bad <- grep("(^|/)[.]_", files, value = TRUE); if (length(bad)) stop(length(bad), " AppleDouble files in src/rust/vendor.tar.xz", call. = FALSE)'
    @echo "✅ Crates vendored!"

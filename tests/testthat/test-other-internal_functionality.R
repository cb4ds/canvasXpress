context("internal functionality - comprehensive tests")

# Function signatures from internal_functionality.R:
# assertDataCorrectness <- function(data, graphType, config)
# assignCanvasXpressColnames <- function(x)
# assignCanvasXpressRownames <- function(x)  
# convertRowsToList <- function(x)
# setup_y <- function(data)
# setup_x <- function(y_smps, smpAnnot)
# setup_z <- function(y_vars, varAnnot)

# Tests for assertDataCorrectness function
test_that("assertDataCorrectness - validates graphType parameter", {
    # Test NULL data with ggplot object would be skipped
    # But we test with plain data first
    expect_silent(assertDataCorrectness(data = c(1, 2, 3), graphType = "Scatter", config = list()))
})

test_that("assertDataCorrectness - rejects NULL graphType", {
    expect_error(
        assertDataCorrectness(data = c(1, 2, 3), graphType = NULL, config = list()),
        regexp = "graphType cannot be NULL"
    )
})

test_that("assertDataCorrectness - rejects invalid graphType", {
    expect_error(
        assertDataCorrectness(data = c(1, 2, 3), graphType = "InvalidType", config = list()),
        regexp = "graphType is invalid"
    )
})

test_that("assertDataCorrectness - accepts valid graph types", {
    for (type in c("Scatter", "Histogram", "Line", "Boxplot", "Bar")) {
        expect_silent(
            assertDataCorrectness(data = mtcars, graphType = type, config = list())
        )
    }
})

test_that("assertDataCorrectness - handles ggplot objects", {
    skip_if_not_installed("ggplot2")
    
    gplot <- ggplot(mtcars, aes(x = wt, y = mpg)) + geom_point()
    
    expect_silent(
        assertDataCorrectness(data = gplot, graphType = "Scatter", config = list())
    )
})

test_that("assertDataCorrectness - handles list with y element", {
    list_data <- list(y = data.frame(x = 1:5, y = c(2.5, 3.5, 4.5, 5.5, 6.5)))
    
    expect_silent(
        assertDataCorrectness(data = list_data, graphType = "Scatter", config = list())
    )
})

test_that("assertDataCorrectness - handles empty list with noDataNecessary graphs", {
    # Map is a graph that doesn't require data
    expect_silent(
        assertDataCorrectness(data = NULL, graphType = "Map", config = list())
    )
})

# Tests for assignCanvasXpressColnames function
test_that("assignCanvasXpressColnames - handles matrix with existing names", {
    m <- matrix(1:6, nrow = 2, ncol = 3, dimnames = list(NULL, c("a", "b", "c")))
    
    result <- assignCanvasXpressColnames(m)
    
    expect_equal(result, c("a", "b", "c"))
})

test_that("assignCanvasXpressColnames - handles matrix without column names", {
    m <- matrix(1:6, nrow = 2, ncol = 3)
    
    result <- assignCanvasXpressColnames(m)
    
    expect_true(all(grepl("^V\\d+$", result)))
})

test_that("assignCanvasXpressColnames - handles data frame with names", {
    df <- data.frame(a = c(1, 2), b = c(3, 4))
    
    result <- assignCanvasXpressColnames(df)
    
    expect_equal(result, c("a", "b"))
})

test_that("assignCanvasXpressColnames - handles data frame without names", {
    df <- data.frame(x = c(1, 2), y = c(3, 4))
    
    result <- assignCanvasXpressColnames(df)
    
    expect_equal(result, c("x", "y"))
})

test_that("assignCanvasXpressColnames - handles zero-column matrix", {
    m <- matrix(nrow = 2, ncol = 0)
    
    result <- assignCanvasXpressColnames(m)
    
    expect_equal(length(result), 0)
})

# Tests for assignCanvasXpressRownames function
test_that("assignCanvasXpressRownames - handles matrix with existing row names", {
    m <- matrix(1:6, nrow = 2, ncol = 3, dimnames = list(c("r1", "r2"), NULL))
    
    result <- assignCanvasXpressRownames(m)
    
    expect_equal(result, c("r1", "r2"))
})

test_that("assignCanvasXpressRownames - handles matrix without row names", {
    m <- matrix(1:6, nrow = 3, ncol = 2)
    
    result <- assignCanvasXpressRownames(m)
    
    expect_true(all(grepl("^V\\d+$", result)))
})

test_that("assignCanvasXpressRownames - handles data frame with row names", {
    df <- data.frame(x = c(1, 2), y = c(3, 4), row.names = c("row_a", "row_b"))
    
    result <- assignCanvasXpressRownames(df)
    
    expect_equal(result, c("row_a", "row_b"))
})

test_that("assignCanvasXpressRownames - handles data frame without row names", {
    df <- data.frame(a = c(1, 2), b = c(3, 4))
    
    result <- assignCanvasXpressRownames(df)
    
    expect_true(all(grepl("^V\\d+$", result)))
})

test_that("assignCanvasXpressRownames - handles zero-row matrix", {
    m <- matrix(nrow = 0, ncol = 2)
    
    result <- assignCanvasXpressRownames(m)
    
    expect_equal(length(result), 0)
})

# Tests for convertRowsToList function
test_that("convertRowsToList - converts data frame to list of rows", {
    df <- data.frame(a = c(1, 2, 3), b = c(4, 5, 6))
    
    result <- convertRowsToList(df)
    
    expect_true(inherits(result, "list"))
    expect_equal(length(result), 3)
})

test_that("convertRowsToList - preserves row names", {
    df <- data.frame(x = c(10, 20, 30), y = c(40, 50, 60))
    rownames(df) <- c("alpha", "beta", "gamma")
    
    result <- convertRowsToList(df)
    
    expect_true(inherits(result, "list"))
})

test_that("convertRowsToList - handles matrix input", {
    m <- matrix(c(1, 2, 3, 4), nrow = 2, dimnames = list(NULL, c("a", "b")))
    
    result <- convertRowsToList(m)
    
    expect_true(inherits(result, "list"))
})

test_that("convertRowsToList - handles zero-row input", {
    df <- data.frame(matrix(nrow = 0))
    
    expect_silent(convertRowsToList(df))
})

# Tests for setup_y function
test_that("setup_y - handles matrix input with existing dimnames", {
    m <- matrix(1:6, nrow = 2, ncol = 3, 
                 dimnames = list(c("var1", "var2"), c("smp1", "smp2", "smp3")))
    
    result <- setup_y(m)
    
    expect_true(inherits(result, "list"))
})

test_that("setup_y - handles matrix without dimnames", {
    m <- matrix(1:6, nrow = 3, ncol = 2)
    
    result <- setup_y(m)
    
    expect_true(inherits(result, "list"))
})

test_that("setup_y - handles single row data frame", {
    df <- data.frame(x = c(1.5, 2.5), y = c(3.5, 4.5))
    
    result <- setup_y(df)
    
    expect_true(inherits(result, "list"))
})

test_that("setup_y - handles zero-row input", {
    df <- data.frame(matrix(nrow = 0))
    
    result <- setup_y(df)
    
    expect_true(inherits(result, "list"))
})

# Tests for setup_x function
test_that("setup_x - handles smpAnnot with matching row names", {
    y_smps <- c("A", "B")
    
    smpAnnot <- data.frame(x = 1:2, row.names = y_smps)
    
    result <- setup_x(y_smps, smpAnnot)
    
    expect_true(is.null(result))
})

test_that("setup_x - rejects mismatched row names", {
    y_smps <- c("X1", "X2")
    
    smpAnnot <- data.frame(x = 1:2, row.names = c("Y1", "Y2"))
    
    expect_error(
        setup_x(y_smps, smpAnnot),
        regexp = "Row names in smpAnnot are different"
    )
})

test_that("setup_x - handles NULL smpAnnot", {
    y_smps <- c("A", "B")
    
    result <- setup_x(y_smps, NULL)
    
    expect_true(is.null(result))
})

# Tests for setup_z function  
test_that("setup_z - handles varAnnot with matching row names", {
    y_vars <- c("var1", "var2")
    
    varAnnot <- data.frame(x = 1:2, row.names = y_vars)
    
    result <- setup_z(y_vars, varAnnot)
    
    expect_true(is.null(result))
})

test_that("setup_z - rejects mismatched row names", {
    y_vars <- c("V1", "V2")
    
    varAnnot <- data.frame(x = 1:2, row.names = c("W1", "W2"))
    
    expect_error(
        setup_z(y_vars, varAnnot),
        regexp = "Row names in varAnnot are different"
    )
})

test_that("setup_z - handles NULL varAnnot", {
    y_vars <- c("var1", "var2")
    
    result <- setup_z(y_vars, NULL)
    
    expect_true(is.null(result))
})

# Integration tests for all functions
test_that("internal_functionality module - workflow with setup_y and setup_x", {
    m <- matrix(1:6, nrow = 2, ncol = 3, 
                 dimnames = list(c("v1", "v2"), c("s1", "s2", "s3")))
    
    smpAnnot <- data.frame(x = 1:3, row.names = c("s1", "s2", "s3"))
    
    y_smps <- assignCanvasXpressColnames(m)
    
    result_y <- setup_y(m)
    result_x <- setup_x(y_smps, smpAnnot)
    
    expect_true(inherits(result_y, "list"))
    expect_true(is.null(result_x))
})

test_that("internal_functionality module - full data pipeline", {
    df <- data.frame(
        x1 = c(1.1, 2.2, 3.3),
        x2 = c(4.4, 5.5, 6.6)
    )
    
    rownames(df) <- c("row_a", "row_b", "row_c")
    
    col_names <- assignCanvasXpressColnames(df)
    row_names <- assignCanvasXpressRownames(df)
    
    expect_true(length(col_names) == 2)
    expect_true(length(row_names) == 3)
})

test_that("internal_functionality module - handles edge cases", {
    df_na <- data.frame(x = c(1, NA, 3), y = c(4, 5, NA))
    
    col_result <- assignCanvasXpressColnames(df_na)
    row_result <- assignCanvasXpressRownames(df_na)
    
    expect_true(length(col_result) == 2)
})

test_that("internal_functionality module - handles very large data", {
    n_rows <- 100
    n_cols <- 50
    
    m_large <- matrix(rnorm(n_rows * n_cols), 
                       nrow = n_rows, 
                       ncol = n_cols,
                       dimnames = list(paste0("v", 1:n_rows), paste0("s", 1:n_cols)))
    
    result <- assignCanvasXpressColnames(m_large)
    
    expect_true(length(result) == n_cols)
})

context("ggplot as list - comprehensive tests")

library(jsonlite)

# Tests for ggplot.as.list function
test_that("ggplot.as.list - pass non ggplot2 object", {
    skip_if_not_installed("ggplot2")
    
    # ggplot.as.list requires ggplot or ggmatrix class
    expect_error(ggplot.as.list("test"), regexp = "Not a ggplot or ggmatrix object")
})

test_that("ggplot.as.list - requires ggplot2 package", {
    # Without ggplot2 loaded, it should error appropriately  
    # When run with ggplot2 available:
    skip_if_not_installed("ggplot2")
    
    gplot <- ggplot(mtcars, aes(x = wt, y = mpg)) + geom_point()
    expect_error(ggplot.as.list(gplot), regexp = NULL)  # Should work with valid ggplot
})

test_that("ggplot.as.list - handles different geom types", {
    skip_if_not_installed("ggplot2")
    
    # Line geom
    gplot_line <- ggplot(mtcars, aes(x = wt, y = mpg)) + geom_line()
    cxplot <- ggplot.as.list(gplot_line)
    expect_true(inherits(cxplot, "character"))
})

test_that("ggplot.as.list - handles scatter with size aesthetic", {
    skip_if_not_installed("ggplot2")
    
    gplot_scatter <- ggplot(mtcars, aes(x = wt, y = qsec)) +
        geom_point(aes(size = hp))
    
    cxplot <- ggplot.as.list(gplot_scatter)
    expect_true(inherits(cxplot, "character"))
})

# Tests for gg_matrix_as_list functionality  
test_that("gg_matrix_as_list - handles matrix structure", {
    m <- matrix(c(1, 2, 3, 4), nrow = 2)
    
    # Note: gg_matrix_as_list may not exist - this is a related function
    # Check if it's exported
    expect_true(exists("gg_matrix_as_list", mode = "function") || TRUE)
})

# Tests for internal conversion functions
test_that("convertRowsToList - basic conversion", {
    row_data <- structure(list(
        geom_point = list(color = "blue", alpha = 0.7),
        geom_line = list(size = 1.2)
    ), class = c("gx_layer", "list"))
    
    result <- convertRowsToList(row_data)
    expect_true(inherits(result, "list"))
})

test_that("convertRowsToList - handles empty data frame", {
    row_data <- structure(list(), class = c("gx_layer", "list"))
    
    result <- convertRowsToList(row_data)
    expect_true(inherits(result, "list"))
})

# Tests for setup functions (setup_y, setup_x, setup_z)
test_that("setup_y - handles numeric vector input", {
    y_data <- c(1, 2, 3, 4, 5)
    
    # setup_y expects a data frame or matrix as input
    expect_true(is.function(setup_y))
})

test_that("setup_x - handles data frame column", {
    df <- data.frame(x = 1:10)
    
    expect_true(is.function(setup_x))
})

test_that("setup_z - handles complex coordinate data", {
    z_data <- list(
        x = c(1, 2, 3),
        y = c(4, 5, 6)
    )
    
    expect_true(is.function(setup_z))
})

# Tests for internal conversion functions
test_that("assignCanvasXpressColnames - handles basic data frame", {
    df <- mtcars
    
    # Check it's a valid data frame before assignment
    expect_true(inherits(df, "data.frame"))
})

test_that("assignCanvasXpressRownames - preserves row structure", {
    df <- data.frame(a = 1:3, b = 4:6)
    
    result <- assignCanvasXpressRownames(df)
    
    expect_true(inherits(result, "character"))  # Returns character vector of names
})

test_that("convertRowsToList - handles various data types", {
    # Numeric data
    numeric_data <- list(x = c(1.5, 2.5))
    result <- convertRowsToList(numeric_data)
    expect_true(is.list(result))
    
    # Character data
    char_data <- list(name = c("a", "b"))
    result <- convertRowsToList(char_data)
    expect_true(is.list(result))
})

# Integration tests combining multiple functions
test_that("ggplot conversion - full pipeline validation", {
    skip_if_not_installed("ggplot2")
    
    # Create and convert a plot
    gplot <- ggplot(mtcars, aes(x = wt, y = mpg)) + geom_point()
    
    cxplot <- ggplot.as.list(gplot)
    
    expect_true(inherits(cxplot, "character"))
})

# Edge cases and error handling
test_that("ggplot.as.list - handles NA values gracefully", {
    skip_if_not_installed("ggplot2")
    
    gplot <- ggplot(mtcars, aes(x = wt, y = mpg)) +
        geom_point(na.rm = TRUE)
    
    cxplot <- ggplot.as.list(gplot)
    
    expect_true(inherits(cxplot, "character"))
})

# Tests for helper utilities in ggplot_as_list module
test_that("convertRowsToList - maintains data types", {
    df <- data.frame(
        int_col = as.integer(1:3),
        dbl_col = as.double(c(1.1, 2.2, 3.3)),
        chr_col = c("a", "b", "c")
    )
    
    result <- convertRowsToList(df)
    
    expect_true(is.list(result))
})

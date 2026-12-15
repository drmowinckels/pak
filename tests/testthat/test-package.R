fake_pkg <- function(lib, name) {
  dir.create(file.path(lib, name), recursive = TRUE)
  writeLines(
    c(paste("Package:", name), "Version: 1.0.0"),
    file.path(lib, name, "DESCRIPTION")
  )
}

test_that("pkg_remove() removes a package", {
  skip_on_cran()
  lib <- test_temp_dir()
  fake_pkg(lib, "pakremovea")
  fake_pkg(lib, "pakremoveb")

  pkg_remove("pakremovea", lib = lib)
  expect_equal(dir(lib), "pakremoveb")
})

test_that("pkg_remove() removes a character vector of packages", {
  skip_on_cran()
  lib <- test_temp_dir()
  fake_pkg(lib, "pakremovea")
  fake_pkg(lib, "pakremoveb")
  fake_pkg(lib, "pakremovec")

  pkg_remove(c("pakremovea", "pakremoveb"), lib = lib)
  expect_equal(dir(lib), "pakremovec")
})

test_that("install_order() puts hard dependencies first", {
  deps <- function(package, type) {
    data.frame(package = package, type = type, stringsAsFactors = FALSE)
  }
  data <- data.frame(
    package = c("top", "self", "mid", "leaf"),
    stringsAsFactors = FALSE
  )
  data$deps <- list(
    deps(
      c("mid", "R", "notthere", "leaf"),
      c("Imports", "Depends", "Imports", "Suggests")
    ),
    deps(c("self", "top"), c("Suggests", "suggests")),
    deps(c("leaf", "utils"), c("LinkingTo", "imports")),
    deps(character(), character())
  )

  ord <- install_order(data)
  expect_setequal(ord, 1:4)
  expect_true(ord[data$package == "leaf"] < ord[data$package == "mid"])
  expect_true(ord[data$package == "mid"] < ord[data$package == "top"])
})

test_that("install_order() handles empty data and dependency loops", {
  deps <- function(package) {
    data.frame(package = package, type = "Imports", stringsAsFactors = FALSE)
  }
  data <- data.frame(package = character(), stringsAsFactors = FALSE)
  data$deps <- list()
  expect_identical(install_order(data), integer())

  data <- data.frame(package = c("a", "b", "c"), stringsAsFactors = FALSE)
  data$deps <- list(deps("b"), deps("a"), deps("a"))
  expect_setequal(install_order(data), 1:3)
})

test_that("install_order() is valid for every build of a package", {
  deps <- function(package) {
    data.frame(
      package = package,
      type = rep("Imports", length(package)),
      stringsAsFactors = FALSE
    )
  }
  data <- data.frame(
    package = c("b", "a", "x", "b", "a", "x"),
    platform = rep(c("source", "binary"), each = 3),
    stringsAsFactors = FALSE
  )
  data$deps <- list(
    deps("a"),
    deps("x"),
    deps(character()),
    deps("a"),
    deps(character()),
    deps(character())
  )

  ord <- install_order(data)
  expect_setequal(ord, 1:6)
  src <- data$platform == "source"
  expect_true(ord[src][2] < ord[src][1])
  expect_true(ord[src][3] < ord[src][2])
  expect_true(ord[!src][2] < ord[!src][1])
})

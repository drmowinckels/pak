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
      c("leaf", "mid", "R", "notthere"),
      c("Imports", "Depends", "Depends", "Imports")
    ),
    deps(c("self", "leaf"), c("Imports", "imports")),
    deps(c("leaf", "utils"), c("LinkingTo", "imports")),
    deps("top", "Suggests")
  )

  expect_identical(install_order(data), c(4L, 2L, 3L, 1L))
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
  expect_identical(install_order(data), 1:3)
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

test_that("pkg_deps() and pkg_download() return install_order", {
  skip_on_cran()
  local_source_repo()

  dp <- suppressMessages(pkg_deps("paktesta"))
  expect_lt(
    dp$install_order[dp$package == "paktestb"],
    dp$install_order[dp$package == "paktesta"]
  )

  tr <- NULL
  capture.output(tr <- suppressMessages(pkg_deps_tree("paktesta")))
  expect_setequal(tr$install_order, 1:2)

  dl <- suppressMessages(pkg_download(
    "paktesta",
    dest_dir = test_temp_dir(),
    dependencies = NA,
    platforms = "source"
  ))
  expect_lt(
    dl$install_order[dl$package == "paktestb"],
    dl$install_order[dl$package == "paktesta"]
  )
})

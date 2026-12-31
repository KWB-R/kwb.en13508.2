test_that("mergeInspectionData() works", {

  f <- kwb.en13508.2:::mergeInspectionData
  
  f(x = 1)
  
  expect_error(f(x = 1:2))

  x <- list(
    list(
      header.info = "",
      inspections = data.frame(file = "a", id = 1:2),
      observations = data.frame(inspno = c(1L, 1L, 2L, 2L, 2L))
    ),
    list(
      header.info = "",
      inspections = data.frame(file = "b", id = 1:3),
      observations = data.frame(inspno = c(1L, 2L, 3L))
    )
  )
  
  result <- f(x)
  
  expected <- rbind(x[[1L]]$inspections, x[[2L]]$inspections)
  expected$inspno <- 1:5
  expect_identical(result$inspections, expected)
  
  expect_identical(
    result$observations$inspno, 
    c(1L, 1L, 2L, 2L, 2L, 3L, 4L, 5L)
  )
})

test_that("inspections without observations still get a number", {

  x <- list(
    header.info = "",
    inspections = data.frame(AAA = letters[1:3]),
    observations = data.frame(inspno = c(1L, 3L))
  )

  single <- mergeInspectionData(list(x))
  expect_identical(single$inspections$inspno, 1:3)
  expect_identical(single$observations, x$observations)

  merged <- mergeInspectionData(list(single, single))
  expect_identical(merged$inspections$inspno, 1:6)
  expect_identical(merged$observations$inspno, c(1L, 3L, 4L, 6L))
})

test_that("inspection numbers do not change the EU file format", {

  x <- kwb.en13508.2:::getExampleData()
  merged <- mergeInspectionData(list(x))

  for (version in 1:3) {
    expect_identical(
      writeEuCodedFile(merged, version = version, dbg = FALSE),
      writeEuCodedFile(x, version = version, dbg = FALSE)
    )
  }
})

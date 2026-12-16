# Tests for internal functions: `pad_vol` and `merge_kwargs`.
# (`crop_vol`, `uncrop_vol` and `vox_locations` were moved to fMRItools.)

test_that("pad_vol pads each side of each dimension as asked", {
  x <- array(seq(24), dim=c(2, 3, 4))
  padding <- cbind(c(1, 0, 2), c(0, 3, 1))
  y <- pad_vol(x, padding, fill=-1)
  expect_equal(dim(y), c(3, 6, 7))
  expect_identical(y[2:3, 1:3, 3:6], array(as.numeric(seq(24)), dim=c(2, 3, 4)))
  expect_equal(sum(y == -1), 3*6*7 - 24)

  # No padding.
  expect_equal(pad_vol(x, matrix(0, nrow=3, ncol=2)), x)

  # 4D: the fourth dimension is not padded.
  x4 <- array(seq(48), dim=c(2, 3, 4, 2))
  y4 <- pad_vol(x4, padding, fill=0)
  expect_equal(dim(y4), c(3, 6, 7, 2))
  expect_equal(y4[,,,2], pad_vol(x4[,,,2], padding, fill=0))
})

test_that("pad_vol checks its arguments", {
  x <- array(1, dim=c(2, 2, 2))
  expect_error(pad_vol(matrix(1, 2, 2), matrix(0, 3, 2)), "3D or 4D")
  expect_error(pad_vol(x, 1), "three rows and two columns")
  expect_error(pad_vol(x, matrix(0, 2, 3)), "three rows and two columns")
  expect_error(pad_vol(x, cbind(c(-1, 0, 0), 0)), "non-negative integers")
  expect_error(pad_vol(x, cbind(c(0.5, 0, 0), 0)), "non-negative integers")
  expect_error(pad_vol(x, cbind(c(NA, 0, 0), 0)), "non-negative integers")
})

test_that("merge_kwargs returns the union of the kwargs, visibly", {
  out <- withVisible(merge_kwargs(list(a=1, b="x"), list(b="x", c=NULL, d=3)))
  expect_true(out$visible)
  expect_identical(out$value, list(a=1, b="x", c=NULL, d=3))

  # Empty lists.
  expect_identical(merge_kwargs(list(a=1), list()), list(a=1))
  expect_identical(merge_kwargs(list(), list(b=2)), list(b=2))
  expect_identical(merge_kwargs(list(), list()), list())
  expect_identical(merge_kwargs(NULL, NULL), list())
  expect_identical(merge_kwargs(NULL, list(b=2)), list(b=2))

  # `NULL` values are kept, and can agree.
  expect_identical(merge_kwargs(list(a=NULL), list(a=NULL, b=NULL)), list(a=NULL, b=NULL))
})

test_that("merge_kwargs keeps the entries without names", {
  expect_identical(merge_kwargs(list(a=1), list(2)), list(a=1, 2))
  expect_identical(merge_kwargs(list(1, a=2), list(3, a=2)), list(1, a=2, 3))
  expect_identical(merge_kwargs(list(1), list(1)), list(1, 1))
})

test_that("merge_kwargs names the kwargs in disagreement", {
  err <- tryCatch(
    merge_kwargs(list(a=1, b=2, c=1:3, d="x"), list(b=3, d="x", c=list(1, 2), e=4)),
    error=function(e){ conditionMessage(e) }
  )
  expect_equal(err, paste0(
    "A keyword argument(s) was provided twice with different values. ",
    "Here is the kwarg(s) in disagreement:\n",
    "The first kwarg(s) was:\n\"b = 2\", \"c = 1:3\".\n",
    "The second kwarg(s) was:\n\"b = 3\", \"c = list(1, 2)\".\n",
    "Note that a kwarg only has to be provided to one of these. ",
    "Place the correct value in the first location and remove the kwarg ",
    "from the second location"
  ))

  # The values are compared with `identical`, and the message shows how they
  # differ.
  expect_error(merge_kwargs(list(a=1), list(a=1L)), "\"a = 1\".*\"a = 1L\"")
  expect_error(merge_kwargs(list(a="1"), list(a=1)), "\"a = \"1\"\".*\"a = 1\"")

  # A kwarg which is twice in the second list: both are compared.
  expect_error(merge_kwargs(list(a=1), list(a=1, a=2)), "\"a = 1\".*\"a = 2\"")
  expect_identical(merge_kwargs(list(a=1), list(a=1, a=1, b=2)), list(a=1, b=2))

  # Labels and the extra message.
  expect_error(
    merge_kwargs(list(a=1), list(a=2), labelA="legend kwarg", labelB="`...` kwarg", extraMsg="Fix it."),
    "The legend kwarg was:\n\"a = 1\".\nThe `...` kwarg was:\n\"a = 2\".\nFix it.$"
  )

  # Long values are cut short.
  err <- tryCatch(
    merge_kwargs(list(a=seq(1000)/7), list(a=2)), error=function(e){ conditionMessage(e) }
  )
  expect_lt(nchar(err), 400)
})

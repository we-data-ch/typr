{
test_that("circle with the right radius" |> as.Character(), {
`c1` <- new_circle("c1" |> as.Character(), 4L |> as.Integer())

expect_equal(c1$radius, 4L |> as.Integer())
})
}
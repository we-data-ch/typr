default <- coords$`.test_default`
right <- coords$`.test_right`
move <- coords$`.test_move`
{
test_that("non-method members are visible in tests" |> typr_as_Character(), {
`center` <- default()

move(center, right)
})
}
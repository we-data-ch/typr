`%%`, `%/%` and every user `%op%` had the weakest precedence: `7 %% 2 + 2000` was read as
`7 %% (2 + 2000)` and gave 7, without an error. They now bind like R's: tighter than `* /`, looser
than `$`, `.` and `|>`, and to the left. The expected values are those R gives.

.typr_registry <- list(
  Money = list(name = "Money", kind = "record", package = "optest", origin = "package", exported = TRUE, constructor = "Money", validator = "validate_Money", coercer = NULL, fields = list(c = list(type = "int", optional = FALSE))),
  Price = list(name = "Price", kind = "record", package = "optest", origin = "package", exported = TRUE, constructor = "Price", validator = "validate_Price", coercer = NULL, fields = list(p = list(type = "int", optional = FALSE))),
  Left = list(name = "Left", kind = "record", package = "optest", origin = "package", exported = TRUE, constructor = "Left", validator = "validate_Left", coercer = NULL, fields = list(a = list(type = "int", optional = FALSE))),
  Right = list(name = "Right", kind = "record", package = "optest", origin = "package", exported = TRUE, constructor = "Right", validator = "validate_Right", coercer = NULL, fields = list(b = list(type = "int", optional = FALSE)))
)
attr(.typr_registry, "generator") <- list(compiler = "0.7.1", schema_version = 2L, sources = "sha256:7f7c2f4c6e694991cdf5cffcb521ea16cbf2dfffd76c3d2f703242db58cc818f")

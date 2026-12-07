# The error codes of the refusals the Python wrapper and its MCP server make
# before R runs. They are listed here, with the codes of R, so
# lago_error_codes() names every code an agent can get. See
# R/lago_error_catalog.R.
.lago_errors_python <- data.frame(
  code = c(
    "argument_invalid",
    "center_level_columns_without_structure",
    "costs_given_twice",
    "data_given_twice",
    "total_column_missing",
    "treatment_value_missing",
    "unknown_tool"
  ),
  description = c(
    "An argument of an MCP tool call is not one the tool takes, or does not have the type its schema gives.",
    "Columns of center level data were named without input_data_structure = \"center_level\".",
    "Both cost_list_of_vectors and unit_costs were given.",
    "Both data_csv and data_records were given.",
    "A successes column was named without the total column it is divided by.",
    "A group column was named without the treatment value that marks treated rows.",
    "An MCP tool call names a tool the server does not have."
  ),
  stringsAsFactors = FALSE
)

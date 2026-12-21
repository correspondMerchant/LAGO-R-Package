# The error codes of the refusals the MCP servers make before the LAGO
# functions run: the Python wrapper and its server, and the tools of
# lago_tools() in R. They are listed here, with the other codes of R, so
# lago_error_codes() names every code an agent can get. See
# R/lago_error_catalog.R.
.lago_errors_python <- data.frame(
  code = c(
    "argument_invalid",
    "center_level_columns_without_structure",
    "costs_given_twice",
    "data_csv_unreadable",
    "data_given_twice",
    "dataset_unknown",
    "result_unknown",
    "total_column_missing",
    "treatment_value_missing",
    "unknown_tool"
  ),
  description = c(
    "An argument of an MCP tool call is not one the tool takes, or does not have the type its schema gives.",
    "Columns of center level data were named without input_data_structure = \"center_level\".",
    "Both cost_list_of_vectors and unit_costs were given.",
    "The file named by data_csv does not exist, or is a folder.",
    "More than one of data_csv, data_records and dataset_id was given.",
    "A dataset_id names no dataset the MCP server keeps, so load the data again.",
    "A result_id names no result the MCP server keeps, so run optimize again.",
    "A successes column was named without the total column it is divided by.",
    "A group column was named without the treatment value that marks treated rows.",
    "An MCP tool call names a tool the server does not have."
  ),
  stringsAsFactors = FALSE
)

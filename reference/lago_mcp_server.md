# Serve the LAGO tools to an AI agent over MCP

`lago_mcp_server()` serves the tools of
[`lago_tools()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_tools.md)
with the Model Context Protocol, so an MCP client, such as Claude
Desktop, Claude Code or another AI agent, can call them. It runs in R
alone, with no Python, through
[`mcptools::mcp_server()`](https://posit-dev.github.io/mcptools/reference/server.html).
The server speaks over standard input and output (stdio): the client
starts it as a program and talks to it through its input and output. It
opens no port, and it offers no tools beside the LAGO tools.

## Usage

``` r
lago_mcp_server()
```

## Value

It does not return while the server runs. It is called for its side
effect.

## Details

The function blocks until the client closes the server, and is not meant
to be called in an interactive session. To add the server to a client,
give the client this command in its configuration file:

    {
      "mcpServers": {
        "lago": {
          "command": "Rscript",
          "args": ["-e", "LAGOtrials::lago_mcp_server()"]
        }
      }
    }

With Claude Code, run this in a terminal instead:

    claude mcp add lago -- Rscript -e "LAGOtrials::lago_mcp_server()"

The server needs the ellmer and mcptools packages. It serves tools only.
The Python server also serves prompts, and the example datasets, help
pages and error codes as resources, as mcptools serves no prompts or
resources.

When the client asks for progress, by sending a progress token with a
tool call, the server sends progress messages while `sensitivity` and
`budget` run: "run 3 of 8" after each run of a sweep, and the number of
runs done so far for a budget search, whose total is not known in
advance. It reads the token from the request mcptools holds, so with a
version of mcptools that holds it in another way, there is no progress,
and the results are the same.

## See also

[`lago_tools()`](https://correspondmerchant.github.io/LAGO-R-Package/reference/lago_tools.md)
for the tools and what they return.

## Examples

``` r
if (FALSE) { # \dontrun{
# run by an MCP client, not in an interactive session
LAGOtrials::lago_mcp_server()
} # }
```

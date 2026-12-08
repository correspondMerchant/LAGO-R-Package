# The LAGOtrials MCP server, with R, the LAGOtrials R package and the Python
# wrapper inside, so an MCP client needs nothing else installed.
#
# The server talks over stdio only. It opens no port, and the image publishes
# none. Run it with `docker run -i --rm --network none` and, to read CSV
# files, mount their folder read-only, as in `-v "$PWD/data:/data:ro"`.
#
# Build from the root of the repository:
#   docker build -f docker/Dockerfile -t lagotrials-mcp .

FROM rocker/r-ver:4.5.2

LABEL org.opencontainers.image.title="lagotrials-mcp" \
      org.opencontainers.image.description="MCP server for LAGOtrials, Learn-As-you-GO adaptive trial optimization" \
      org.opencontainers.image.source="https://github.com/correspondMerchant/LAGO-R-Package" \
      org.opencontainers.image.licenses="GPL-3.0-only" \
      io.modelcontextprotocol.server.name="io.github.correspondmerchant/lagotrials"

# Python for the wrapper and the server, and the system libraries the R
# package's dependencies build against
RUN apt-get update \
    && apt-get install -y --no-install-recommends \
       python3 python3-venv python3-dev build-essential \
       libcurl4-openssl-dev libssl-dev libxml2-dev zlib1g-dev \
    && rm -rf /var/lib/apt/lists/*

# The R package and its dependencies, as binaries where rocker's repository has
# them. The package's own source is copied in, so the image matches the
# commit it is built from.
COPY DESCRIPTION NAMESPACE /tmp/lagotrials/
RUN Rscript -e 'install.packages("remotes")' \
    && Rscript -e 'remotes::install_deps("/tmp/lagotrials", dependencies = c("Depends", "Imports", "LinkingTo"))'
COPY . /tmp/lagotrials
RUN R CMD INSTALL --no-test-load /tmp/lagotrials \
    && rm -rf /tmp/lagotrials/.git

# The Python wrapper and the MCP server, in their own virtual environment
RUN python3 -m venv /opt/lagotrials \
    && /opt/lagotrials/bin/pip install --no-cache-dir "/tmp/lagotrials/python[mcp]" \
    && rm -rf /tmp/lagotrials

# run as a user without root
RUN useradd --create-home --uid 10001 lago
USER lago
WORKDIR /home/lago
ENV PATH="/opt/lagotrials/bin:${PATH}" \
    R_HOME="/usr/local/lib/R" \
    LD_LIBRARY_PATH="/usr/local/lib/R/lib"

ENTRYPOINT ["lago-mcp"]

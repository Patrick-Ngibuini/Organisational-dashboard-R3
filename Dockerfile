# R 4.6.2, the version renv.lock was made with. rocker/r-ver points R at
# Posit Package Manager, which has Linux binaries, so the restore below
# downloads packages instead of compiling them.
FROM rocker/r-ver:4.6.2

# System libraries some packages link against: curl and openssl (httr, plotly),
# libxml2, glpk and gmp (igraph), ICU (stringi), libuv (fs, httpuv), zlib.
RUN apt-get update \
 && apt-get install -y --no-install-recommends \
      libcurl4-openssl-dev libssl-dev libxml2-dev libglpk-dev libgmp-dev libicu-dev \
      libuv1-dev zlib1g-dev \
 && rm -rf /var/lib/apt/lists/*

WORKDIR /app

# Restore the packages first, from the lockfile only, so this layer is reused
# until renv.lock changes. .Rprofile activates renv, which installs itself.
COPY renv.lock .Rprofile ./
COPY renv/activate.R renv/settings.json renv/
# The lockfile names the CRAN mirror; use the image's binary repository instead.
RUN RENV_CONFIG_REPOS_OVERRIDE="$CRAN" R -s -e "renv::restore(prompt = FALSE)"

# The app itself. data/ and db/ are mounted by docker-compose.yml.
COPY Organisational-dashboard-R3.Rproj app.R ./
COPY R/ R/
COPY www/ www/

EXPOSE 3838
CMD ["R", "-s", "-e", "shiny::runApp(host = '0.0.0.0', port = 3838, launch.browser = FALSE)"]

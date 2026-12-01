FROM ghcr.io/kgcsport/shiny-apps-base:latest

# Test-only packages (not in base image)
RUN R -e "install.packages(c('testthat', 'httr2'), repos='https://cloud.r-project.org')"

# Copy app code (fast layer — rebuilds whenever apps/ changes)
RUN rm -rf /srv/shiny-server/*
COPY apps/ /srv/shiny-server/
COPY tests/ /srv/shiny-server/tests/
COPY scripts/ /srv/shiny-server/scripts/
COPY shiny-server.conf.template /etc/shiny-server/shiny-server.conf.template
COPY docker-entrypoint.sh /usr/local/bin/docker-entrypoint.sh
RUN chmod +x /usr/local/bin/docker-entrypoint.sh
# Fail the image build before publication if the main Shiny app cannot even
# be parsed. Runtime startup is exercised separately by the staging smoke test.
RUN Rscript --vanilla -e "parse(file='/srv/shiny-server/class-job-market/app.R'); cat('class-job-market parse OK\n')"
RUN Rscript --vanilla -e "parse(file='/srv/shiny-server/bonus-pot/app.R'); cat('bonus-pot parse OK\n')"
RUN Rscript --vanilla -e "parse(file='/srv/shiny-server/price-war/app.R'); cat('price-war parse OK\n')"
RUN Rscript --vanilla -e "parse(file='/srv/shiny-server/club-insurance-game/app.R'); cat('risk-insurance parse OK\n')"
RUN Rscript --vanilla -e "parse(file='/srv/shiny-server/coordination-games/app.R'); cat('coordination-games redirect parse OK\n')"
# Fail the image build before publication if a suite fails. The suites run
# side by side, one per CPU, and print one line each; a failing suite prints
# the end of its log. The list is tests/build-suites.txt.
RUN bash /srv/shiny-server/tests/run-all.sh --list /srv/shiny-server/tests/build-suites.txt

ENTRYPOINT ["/usr/local/bin/docker-entrypoint.sh"]

FROM haskell:9.6.7-bullseye AS builder




RUN set -eux; \
    sed -i 's|deb.debian.org/debian-security|archive.debian.org/debian-security|g' /etc/apt/sources.list; \
    apt-get -o Acquire::Check-Valid-Until=false update; \
    apt-get install -y --no-install-recommends curl ca-certificates gnupg pkgconf; \
    curl -fsSL https://www.postgresql.org/media/keys/ACCC4CF8.asc -o /usr/share/keyrings/pgdg.asc; \
    echo "deb [signed-by=/usr/share/keyrings/pgdg.asc] https://apt-archive.postgresql.org/pub/repos/apt bullseye-pgdg main" > /etc/apt/sources.list.d/pgdg.list; \
    apt-get update; \
    apt-get install -y --no-install-recommends libpq-dev=18.6-1.pgdg11+2; \
    rm -rf /var/lib/apt/lists/*




WORKDIR /app

COPY cabal.project ./
COPY hit/hit.cabal hit/
COPY hit-cli/hit-cli.cabal hit-cli/

COPY hit/src hit/src
COPY hit/app hit/app
COPY hit/test hit/test
COPY hit-cli/src hit-cli/src

RUN mkdir -p /root/.cabal && \
    printf 'repository hackage.haskell.org\n  url: https://hackage.haskell.org/\n  secure: False\n' > /root/.cabal/config && \
    cabal update && \
    cabal configure --disable-documentation --disable-tests --disable-benchmarks && \
    cabal build hit:hit-server --only-dependencies

RUN cabal build hit:hit-server

RUN cabal install hit:hit-server --install-method=copy --installdir=/app/bin

FROM debian:bookworm-slim

RUN set -eux; \
    apt-get update; \
    apt-get install -y --no-install-recommends libpq5 libgmp10; \
    rm -rf /var/lib/apt/lists/*

WORKDIR /app

COPY --from=builder /app/bin/hit-server /app/bin/hit-server

EXPOSE 8080

ENV DATABASE_URL="postgresql://hit:hit@postgres:5432/hit"

CMD ["/app/bin/hit-server"]

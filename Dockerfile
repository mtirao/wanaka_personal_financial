# syntax=docker/dockerfile:1

# Stage 1: compile the Haskell backend (matches stack.yaml: GHC 9.10.3 + lts-24.44)
FROM haskell:9.10.3-slim-bookworm AS builder

RUN apt-get update && apt-get install -y --no-install-recommends \
    libpq-dev \
    pkg-config \
    zlib1g-dev \
    ca-certificates \
    && rm -rf /var/lib/apt/lists/*

WORKDIR /build

# 1) Build dependencies first so they stay cached across app/frontend changes
COPY stack.yaml stack.yaml.lock* package.yaml ./
RUN mkdir -p app src/api src/auth src/controller src/db src/domain src/dto test \
    && printf 'module Main where\nmain :: IO ()\nmain = pure ()\n' > app/Main.hs \
    && printf 'module Main where\nmain :: IO ()\nmain = pure ()\n' > test/Spec.hs \
    && stack build --only-dependencies --no-terminal \
    && rm -rf app src

# 2) Build the backend executable
COPY app ./app
COPY src ./src
RUN stack build --no-terminal --copy-bins --local-bin-path /out

# Stage 2: minimal runtime image containing the backend binary + built React SPA
FROM debian:bookworm-slim AS runtime

RUN apt-get update && apt-get install -y --no-install-recommends \
    libpq5 \
    libgmp10 \
    libffi8 \
    zlib1g \
    ca-certificates \
    && rm -rf /var/lib/apt/lists/*

RUN useradd --system --create-home --uid 10001 appuser
WORKDIR /app

COPY --from=builder /out/wanaka-personal-financial-backend /app/wanaka-personal-financial-backend
COPY public /app/public

ENV PORT=8080 \
    STATIC_DIR=/app/public \
    SESSION_SECURE_COOKIE=true \
    DB_POOL_SIZE=5 \
    PGSSLMODE=require

USER appuser
EXPOSE 8080

ENTRYPOINT ["/app/wanaka-personal-financial-backend"]

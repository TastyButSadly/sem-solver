FROM python:3.12-slim AS build
WORKDIR /src
COPY pyproject.toml README.md LICENSE ./
COPY src ./src
COPY SimplestEquation/Kernel ./SimplestEquation/Kernel
COPY SimplestEquation/PacletInfo.wl ./SimplestEquation/PacletInfo.wl
RUN python -m pip wheel --no-deps --wheel-dir /wheels .

FROM python:3.12-slim
LABEL org.opencontainers.image.source="https://github.com/TastyButSadly/sem-solver" \
      org.opencontainers.image.description="SEM Solver CLI and MCP server. Supply a licensed Linux Wolfram runtime for symbolic calculations." \
      org.opencontainers.image.licenses="MIT"
COPY --from=build /wheels /wheels
RUN python -m pip install --no-cache-dir --no-index /wheels/*.whl && useradd --create-home --shell /bin/bash sem
USER sem
WORKDIR /home/sem
ENTRYPOINT ["sem"]
CMD ["examples"]

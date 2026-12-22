# Python client image. Supply a compatible Linux Wolfram installation at runtime.
# Note: Wolfram Engine requires a licensed/activated volume mounted at runtime
# (e.g. -v ~/.WolframEngine:/home/sem/.WolframEngine) or a pre-activated base image.
FROM python:3.11-slim

RUN useradd --create-home --shell /bin/bash sem
WORKDIR /app

COPY pyproject.toml README.md LICENSE ./
COPY src ./src
COPY SimplestEquation/Kernel ./SimplestEquation/Kernel
COPY SimplestEquation/PacletInfo.wl ./SimplestEquation/PacletInfo.wl

RUN pip install --no-cache-dir . && chown -R sem:sem /app

USER sem
EXPOSE 8765
ENTRYPOINT ["sem"]
CMD ["doctor"]

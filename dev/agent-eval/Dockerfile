# For run.sh --fresh only: a machine with no R, to test the install steps.
FROM ubuntu:24.04
ENV DEBIAN_FRONTEND=noninteractive
RUN apt-get update \
	&& apt-get install -y --no-install-recommends curl git ca-certificates \
	&& rm -rf /var/lib/apt/lists/*
# Ubuntu 24.04 ships a default "ubuntu" user (uid 1000); use our own instead.
RUN useradd --create-home --shell /bin/bash agent
USER agent
WORKDIR /home/agent
ENV PATH="/home/agent/.local/bin:${PATH}" \
	DISABLE_AUTOUPDATER=1
RUN curl -fsSL https://claude.ai/install.sh | bash \
	&& echo '{"hasCompletedOnboarding": true}' > /home/agent/.claude.json \
	&& mkdir -p /home/agent/work
WORKDIR /home/agent/work

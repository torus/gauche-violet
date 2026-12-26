FROM practicalscheme/gauche:0.9.15

# The base image tracks Debian testing, whose package index can
# point at already-removed .deb files; use the stable suite instead.
RUN sed -i 's/testing/trixie/g' /etc/apt/sources.list.d/*.sources /etc/apt/sources.list 2>/dev/null; \
    rm -rf /var/lib/apt/lists/* && apt-get update && apt-get install -y --no-install-recommends libuv1 libuv1-dev && rm -rf /var/lib/apt/lists/*

WORKDIR /work
RUN curl -L -O https://github.com/torus/gauche-rheingau/releases/download/v0.1.1/rheingau-0.1.1.tgz
RUN gauche-package install rheingau-*.tgz

RUN curl -L -O https://github.com/torus/gauche-violet/releases/download/v1.0.0/violet-1.0.0.tar.gz
RUN pwd && ls && tar xvfz v*.tar.gz

WORKDIR /code
RUN make -C /work/violet-* install

CMD bash

FROM practicalscheme/gauche:0.9.15

# Build libuv from source: the base image tracks Debian testing,
# whose apt index can point at already-removed .deb files.
ARG LIBUV_VERSION=1.48.0
ARG LIBUV_SHA256=7f1db8ac368d89d1baf163bac1ea5fe5120697a73910c8ae6b2fffb3551d59fb
RUN curl -fsSL -o /tmp/libuv.tar.gz \
      https://dist.libuv.org/dist/v${LIBUV_VERSION}/libuv-v${LIBUV_VERSION}.tar.gz \
 && echo "${LIBUV_SHA256}  /tmp/libuv.tar.gz" | sha256sum -c - \
 && tar xzf /tmp/libuv.tar.gz -C /tmp \
 && cd /tmp/libuv-v${LIBUV_VERSION} \
 && ./autogen.sh && ./configure --prefix=/usr/local && make -j"$(nproc)" && make install \
 && ldconfig && rm -rf /tmp/libuv.tar.gz /tmp/libuv-v${LIBUV_VERSION}

WORKDIR /work
RUN curl -L -O https://github.com/torus/gauche-rheingau/releases/download/v0.1.1/rheingau-0.1.1.tgz
RUN gauche-package install rheingau-*.tgz

RUN curl -L -O https://github.com/torus/gauche-violet/releases/download/v1.0.0/violet-1.0.0.tar.gz
RUN pwd && ls && tar xvfz v*.tar.gz

WORKDIR /code
RUN make -C /work/violet-* install

CMD bash

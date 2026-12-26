FROM practicalscheme/gauche:0.9.15

RUN rm -rf /var/lib/apt/lists/* && apt-get update && apt-get install -y --no-install-recommends libuv1 libuv1-dev && rm -rf /var/lib/apt/lists/*

WORKDIR /work
RUN curl -L -O https://github.com/torus/gauche-rheingau/releases/download/v0.1.1/rheingau-0.1.1.tgz
RUN gauche-package install rheingau-*.tgz

RUN curl -L -O https://github.com/torus/gauche-violet/releases/download/v1.0.0/violet-1.0.0.tar.gz
RUN pwd && ls && tar xvfz v*.tar.gz

WORKDIR /code
RUN make -C /work/violet-* install

CMD bash

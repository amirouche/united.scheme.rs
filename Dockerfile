# -*- mode: dockerfile; coding: utf-8 -*-
# Every stable Scheme that united supports on Debian (amd64), with a C
# compiler but without the other build dependencies.
#
#   docker build -t united .

FROM debian:stable AS build
ENV DEBIAN_FRONTEND=noninteractive UNITED_PREFIX=/opt/united
ARG UNITED_COMMIT=unknown
COPY . /src
# The shims point at /usr/local/bin/united, so install with it already.
RUN cd /src && sh tools/bundle.sh /usr/local/bin/united && sh docker/build.sh

FROM debian:stable-slim
ENV UNITED_PREFIX=/opt/united
ENV PATH=/opt/united/bin:$PATH
COPY --from=build /usr/local/bin/united /usr/local/bin/united
COPY --from=build /opt/united /opt/united
COPY docker/runtime.sh /tmp/runtime.sh
RUN DEBIAN_FRONTEND=noninteractive sh /tmp/runtime.sh && rm /tmp/runtime.sh
WORKDIR /work
CMD ["/bin/bash"]

FROM ocaml/opam:ubuntu-22.04-ocaml-4.14

# Set environment variables
ENV OPAMROOT=/home/opam/.opam

# Install system dependencies
RUN sudo apt-get update && sudo apt-get install -y \
    pkg-config libgmp-dev libgdbm-dev libdb-dev \
    libsqlite3-dev libev-dev libpam0g-dev libssl-dev \
    zlib1g-dev \
    && sudo rm -rf /var/lib/apt/lists/*

# Install Eliom and required packages
RUN opam install -y \
    eliom js_of_ocaml js_of_ocaml-ppx \
    js_of_ocaml-ppx_deriving_json lwt_ppx \
    bigstringaf dbm sqlite3 ocsipersist-dbm

WORKDIR /home/opam/app

# Copy source code
COPY --chown=opam:opam . .

USER opam

# Create required directories and compile
RUN eval $(opam env) && \
    mkdir -p _deps/src _build/src _server/src _client/src \
    local/var/log/h42n42 local/var/run/h42n42 local/var/data/h42n42 && \
    make all

EXPOSE 8080

CMD ["bash", "-c", "eval $(opam env) && ocsigenserver -c local/etc/h42n42/h42n42-test.conf"]

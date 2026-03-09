#!/bin/bash
eval $(opam env)

run_app() {
  echo "--- Fixing Permissions and Directories ---"
  # This ensures the 'opam' user owns the current folder
  # sudo chown -R opam:opam .
  sudo chown -R opam:opam src static Makefile *.conf _deps _build _server _client local 2>/dev/null || true
  
  # Create directories (now with permission)
  mkdir -p _deps/src _build/src _server/src _client/src local/var/log/h42n42 local/var/run/h42n42
  
  echo "--- Starting Build and Run ---"
  make all
  
  # Run the test server
  ocsigenserver -c local/etc/h42n42/h42n42-test.conf &
  APP_PID=$!
}

# Initial run
run_app

echo "--- Watching for changes in ./src ---"
while inotifywait -r -e modify,create,delete,move ./src; do
  echo "--- Change detected, restarting... ---"
  # Kill the server and its children
  kill $APP_PID 2>/dev/null
  run_app
done
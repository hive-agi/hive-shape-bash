#!/bin/bash
source lib/util.sh

main() {
  greet world
  curl -s http://example.invalid
}

main "$@"

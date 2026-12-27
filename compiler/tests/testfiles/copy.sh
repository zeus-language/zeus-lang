#!/bin/bash

for f in *.zeus; do
  [ -f "$f" ] && touch "${f%.zeus}.ast"
done

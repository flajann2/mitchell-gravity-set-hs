# Applied to haskell-sources.yaml by `make flatpak-sources`.
# h-raylib caps template-haskell below the version GHC 9.14 ships, and
# Setup configure (unlike cabal-install) has no --allow-newer, so drop
# the bound from h-raylib's .cabal file before it is configured.
/^- name: h-raylib$/,/Setup configure/ {
  /Setup configure/ i\
\  - sed -i -E 's/(template-haskell)[[:space:]]*[<>=^][^,]*/\\1/' h-raylib.cabal
}

# Intus

Download `decoy.png`. Open it with Notepad. You will know what to do.

    runghc Intus.hs decoy.png

No packages to install. `Intus.hs` uses only the `base` library
that ships with GHC: it parses the PNG itself, inflates the stored
IDAT blocks, undoes the row filters, and reads the hidden bits.

Or use the online extractor: https://359haskelljunkie.github.io/intus-tool/
Upload `decoy.png` there; the message is read in your browser, no server.

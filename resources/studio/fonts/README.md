# Bundled fonts

`SymbolsNerdFontMono-Regular.woff2` is the Nerd Fonts "Symbols Only" monospace
font from the [v3.5.1 release](https://github.com/ryanoasis/nerd-fonts/releases/tag/v3.5.1)
(`NerdFontsSymbolsOnly.zip`, `SymbolsNerdFontMono-Regular.ttf`, sha256
`fe471e538392f51910faab985fa8e192a39dd3426125edd15b71b3680df0e749`), converted
to WOFF2 with fontTools without other changes.

The Studio terminal (`terminal.css`, `terminal.cljs`) uses it as a fallback for
Powerline and Nerd Font glyphs from prompts and tmux themes, so they render
without a locally installed Nerd Font. Its `unicode-range` covers only the
symbol code points, so plain text never downloads it.

The Nerd Fonts patcher and this font are MIT licensed
(`SymbolsNerdFont-LICENSE`). The bundled glyph sets keep their upstream
licenses (Font Awesome, Material Design Icons, Codicons, Devicons, Octicons,
Powerline, Weather Icons and others), listed with versions in the release's
own `SymbolsNerdFont-README.md`, copied here unchanged.

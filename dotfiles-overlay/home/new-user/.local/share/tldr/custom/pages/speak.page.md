# speak

> Speak text aloud with edge-tts (Microsoft's online TTS).
> When offline, uses the configured offline engine (espeak by default).
> With no arguments, speaks the highlighted text (X selection).
> Running it again while speaking stops playback (toggle).
> PDF-style hard line wrapping is undone by default (see unwrap setting); list items keep a pause each (bullets dropped, numbers read).
> URLs are read as their host (google.com) and citation markers like [12] are skipped.
> A selection that is all comment is read without its markers (//, #, ;;, /* */ ...).

- Speak the current selection:

`speak`

- Speak the given words:

`speak {{some words to say}}`

- Speak text read from stdin:

`echo {{hello}} | speak -`

- Speak with a different voice or speed for this run only:

`speak --voice {{en-GB-RyanNeural}} --rate {{+25%}} {{hello}}`

- Persist a setting for every run, including the super+s keybinding:

`speak --set {{voice=en-GB-RyanNeural}}`

- Make every caller (super+s, Emacs) use the local Kokoro voice; `engine=auto` goes back to edge-tts when online:

`speak --set engine=kokoro`

- Use Kokoro neural TTS when offline instead of espeak (see `kokoro --install`):

`speak --set offline=kokoro`

- Speak a specific string with a specific engine (edge, kokoro, or espeak):

`speak --engine {{kokoro}} {{some words to say}}`

- Show the effective settings and where each comes from:

`speak --show`

- List available voices, optionally filtered:

`speak --voices {{en-GB}}`

- Re-fetch the cached voice list:

`speak --voices --refresh`

- Read the CLIPBOARD instead of the selection in these apps (comma-separated window classes):

`speak --set clipboard_apps={{zathura,evince}}`

- Keep line breaks as-is for this run (unwrap is on by default):

`speak --no-unwrap`

- Speak text from stdin, or just stop if already speaking (for keys that pass the text themselves):

`echo {{text}} | speak --toggle -`

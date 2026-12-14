# My personal voice assistant

See
https://blog.thalheim.io/2026/10/24/building-a-personal-voice-assistant-with-an-attitude-in-2026/
for details.

## Layout

- `src/` (Rust): microphone, wake word, speech recognition, TTS. Runs as
  `voice-assistant.service`.
- `brain/` (Common Lisp): understands requests and runs the skills. Runs as
  `voice-assistant-brain.service`.
  - `brain/skills/*.lisp`: one file per skill (`defcommand`, `defreplies`), or
    several for a big one: `self.lisp` continues `chat.lisp`.
  - `brain/tests/*.lisp`: tests. New files go into `voice-assistant-brain.asd`.
- `tests/golden.tsv`: sentences and the command each must parse to.
- `plan.md`: the assistant on several machines, and how far that is.

## More than one machine

- A skill says what it needs of the machine with `(in-skill name :needs
  (speaker))`; a single command overrides that with `:needs`. The
  capabilities and how each is detected are in `brain/src/needs.lisp`.
- The brain also takes its messages over HTTP on `http.sock`:
  ```sh
  curl --unix-socket "$XDG_RUNTIME_DIR/voice-assistant/http.sock" http://brain/ \
    -d '{"type":"heard","text":"roll a die","now":36000,"today":20801,"origin":"me"}'
  ```
  Callers there are never treated as sitting at the machine.
- On eve it runs as `voice-assistant-brain.service` for missioncontrol's
  assistant page.

## Making a change

1. Write a failing test in `brain/tests/`, then change `brain/skills/` or
   `brain/src/`.
2. Check:
   ```sh
   nix build ../..#voice-assistant-brain   # runs the tests
   ```
   `git add` new files first, or the flake won't see them.
3. Try it on the running brain without a restart:
   ```sh
   va-reload                               # loads this checkout into the live brain
   va-eval --live '(va::action-debug (va::parse-text "power off"))'
   ```

## Updating

```sh
nix run ~/.homesick/repos/dotfiles#hm -- switch
```

This restarts both services. The assistant keeps running while only the brain
restarts.

## Setup

- Routes and nearby places start at home: put the address on the first line of
  `~/.config/voice-assistant/home`.
- The Android TV is driven over adb: enable network debugging on it, put its
  host (or `host:port`) on the first line of `~/.config/voice-assistant/tv`, and
  run `adb connect <host>:5555` once to accept the prompt on the TV.
- Results that don't fit a sentence (a route, a list of places) show in the
  noctalia plugin `mic92/voice-assistant`.

## Debugging

- What was heard: `~/.local/state/voice-assistant/heard.tsv`, recordings of
  misses in `misses/`.
- Wake triggers: `~/.local/state/voice-assistant/wakewords.tsv`.
- Logs: `journalctl --user -u voice-assistant -u voice-assistant-brain`.

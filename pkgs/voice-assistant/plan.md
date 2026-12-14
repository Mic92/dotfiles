# Plan: one assistant on several machines

Status: steps 1 to 4 are implemented, see "Where it stands". Written
2026-12-14.

## Goal

The assistant runs on turingmachine and on eve. It can be reached by voice on
the laptop and by text (later voice) from missioncontrol. Each machine keeps
working when the other is unreachable, and a request runs wherever it can run.

## Where it stands

Done, in this order:

1. **Needs and capabilities** (`brain/src/needs.lisp`). `in-skill` and
   `defcommand` take `:needs`; `perform` answers "I can't get to your lists
   from here" when one is missing. `tests/needs.lisp` runs every command's
   examples and fails when one runs a program its needs do not cover.
2. **A conversation per origin.** `heard` takes an optional `origin`; without
   it the message is from the microphone. The protocol version stayed 1,
   because old clients keep working.
3. **HTTP listener** (`brain/src/http.lisp`) on `http.sock` next to
   `brain.sock`, a small reader of our own. Everything that arrives there
   gets an origin starting with `web/`, whatever it claims.
4. **eve** runs the brain as a system service
   (`machines/eve/modules/voice-assistant.nix`) and missioncontrol has an
   assistant page that posts to its socket.

Where this differs from the design below:

- **No nginx in front of the brain yet.** missioncontrol asks the brain from
  its server side, so device pairing is the check and the browser only
  submits a form. The nginx location comes back with push-to-talk, when the
  page has to reach `/transcribe` itself.
- **The deny list is a property of the capability.** `desktop` and `machine`
  are marked local and are never there for an origin other than the
  microphone. Power, lock and the session commands need one of them.
- **Place:** the weather uses `~/.config/voice-assistant/place` when no place
  is said. For a web origin without that file it asks for a place instead of
  letting the service guess from eve's address. Time comes from the request
  as before, and the service sets `TZ` for the skills that call `date`.
- **eve has no lists, calendar, search or maps yet.** Its PATH has none of
  the tools, so those commands are declined. The kitchen can ask for the
  weather of a named place, conversions, sums, time zones, spelling, news and
  jokes. No shopping list, timer or reminder yet: see the open questions.

## What the code looks like today

- **One dispatch point:** every command runs through `perform`
  (`brain/src/parse.lisp:68`). Routing can be added there without touching the
  skills' bodies.
- **Effects are already funnelled:** skills only reach the world through
  `run`, `spawn`, `launch`, `run-later`, `http-get` and `append-line`
  (`brain/src/effects.lisp`), and tests record them. What a command needs can
  be checked mechanically from the programs it calls.
- **The wire format exists:** ears and brain already speak JSON lines over a
  Unix socket (`heard` in, title/body/speech/notify out). A reply is plain
  text, so it can cross machines as it is.
- **One conversation:** `*conversation*` is a single global "with the one Rust
  client" (previous action, open question, asleep). A second client would
  share follow-ups and the sleep state with the first.
- **Questions are closures:** a reply's `question` holds Lisp functions. They
  cannot be sent to another machine, so a follow-up answer has to go back to
  the brain that asked.
- **Lists are shared already:** `todo` is todoman on a vdirsyncer copy of
  Nextcloud (`cloud.thalheim.io`, on eve). Contacts and calendars come from the
  same place. The laptop copy is in effect an offline cache with a sync timer.
- **Two shopping lists:** the assistant's is "Shopping List (Shannan
  Lekwati)" in Nextcloud; missioncontrol's is a calendar of its own account on
  the stalwart server. "Add milk" by voice does not reach the kitchen today.
- **Not shared:** reminders (transient systemd user timers plus `notify-send`
  and `voice-assistant --say`), the countdown timer (noctalia plugin), the
  notmuch mail index, `~/notes/inbox.md`.
- **Network:** eve resolves `turingmachine.r` (retiolum) and `turingmachine.x`
  (wireguard mesh). eve has 24 cores and enough memory for the speech models.
- **Text needs no Rust:** the brain parses typed text alone (strict and
  fallback tiers). Only the classifier's guess comes from the Rust side.

## What each skill needs

| Need | Skills | Programs behind it |
|---|---|---|
| nothing, or only internet | calc, spell, zones, banter, people, self, chat, core, weather, news, kagi, most of fun and info | numbat, curl, kagi-search |
| shared lists and calendar | notes, contacts, meetings | todo, khard, khal, calendar-cli |
| an API key and the home address | travel | gmaps-cli, `~/.config/voice-assistant/home` |
| the desktop session | desktop, apps, timer, clipboard in info, opening meeting links | niri, noctalia, wl-paste, xdg-open |
| the speaker in front of you | volume, media, sounds in fun | wpctl, playerctl, mpv |
| the mail index | mail | notmuch |
| the TV being reachable | tv | adb |
| this machine itself | system, most of ops (disk, cpu, ip), bluetooth, find-phone | systemctl, df, ps, bluetoothctl, kdeconnect-cli |
| agreed state and a way to ring | reminders | systemd-run, notify-send, `voice-assistant --say` |

I read the program names from the skill files; I did not run each command, so
single commands inside a skill may differ from their file's row.

## Design

### 1. Skills declare needs, nodes probe what they have

- `in-skill` takes `:needs (desktop)` as the default for its commands, and
  `defcommand` can override it.
- A node's capabilities come from probes, not host names: is niri running, is
  there a default audio sink, does `adb connect` answer, does `todo` have a
  config, is there a notmuch database.
- A test runs every command under `fake-effects` and fails when it calls a
  program its declared needs do not cover. This is what keeps the declarations
  honest as skills change.

### 2. Dispatch: here, then a peer, then say so

`perform` becomes: run locally if this node has what the command needs;
otherwise relay to a connected peer that has it; otherwise answer "I can't
reach the TV from here" within about two seconds. Nothing hangs on a timeout
the user has to sit through.

### 3. Relay the utterance, not the parsed action

The hearing brain parses to find out where the command belongs, then forwards
the original `heard` message with an `origin` field. The peer parses it again
and runs it.

- **Why:** fields hold Lisp and Coalton values (clocks, indices into tables)
  that would each need a wire form. The `heard` message already has one.
- **Follow-ups:** the hearing brain remembers "a question is open at peer X"
  and sends the next answer there. This solves the closure problem.
- **Cost:** both brains must run the same skills. `hello` gains a hash of the
  loaded commands; on mismatch a node refuses to relay and says so.

### 4. A conversation per origin

`*conversation*` becomes a table keyed by origin (`turingmachine/mic`,
`eve/web/<device>`). The lock moves with it. Sleep mode stays per origin: a
laptop told to shut up does not silence the kitchen tablet.

### 5. One protocol: the same messages over HTTP

The brain gets an HTTP listener next to the line protocol. Both call the same
`answer` function, so there is one set of messages (`hello`, `heard`, `parse`
and the rest) and two ways to frame them.

- **Framing:** `POST /` with the message as JSON body. The response is JSON
  lines: fillers first, the reply last. This is what the socket carries today,
  one request at a time.
- **Every client is the same client:** the ears, missioncontrol, the laptop's
  brain and a `curl` in a shell all send the same request. missioncontrol
  needs no translation layer, only a form in front of it.
- **On eve:** the brain listens on a Unix socket and nginx proxies
  `https://<host>/` to it and sets the `origin` header; the brain trusts only
  what nginx tells it. Both ways of checking a caller exist on eve already:
  - the laptop presents a client certificate, as `cache2.thalheim.io` does
    with a CA from the secret bunker (`machines/eve/modules/mtls-cache.nix`);
  - browsers are checked with an `auth_request` to missioncontrol's device
    pairing, the way paperless and freshrss ask authelia.
- **Laptop to eve:** a POST through curl, which the brain already uses for
  everything else on the network.
- **Eve to laptop:** the laptop is not reachable from outside, so it holds one
  streaming GET open on which eve sends messages for it, and POSTs each reply
  back.
- **The ears use it too.** The Rust side posts to the brain's local socket
  like everyone else, and the line framing is deleted once it does.
- **The audio side serves HTTP as well.** The Rust program gets its own
  listener: `POST /transcribe` takes audio and returns text, `POST /speak`
  takes text and returns audio, `POST /say` speaks on the machine's own
  speaker. Models stay loaded between requests.
- **Cost in the brain:** an HTTP server. hunchentoot 1.3.1 and woo are both
  in the nixpkgs this flake pins; a minimal HTTP/1.1 reader of our own is the
  alternative, since only nginx and local clients talk to it.
- **Cost in the Rust program:** it has no HTTP code and only `tinyjson` for
  JSON, so the listener and the client are new there. It also opens PipeWire
  for the microphone; on eve it needs a mode that only serves.
- **The eval socket stays off the network.** The brain also listens on
  `eval.sock`, which runs any Lisp it is sent. On eve it is disabled or kept
  readable by its own user only.
- **Peer state:** the laptop is connected while its stream is open; eve is
  reachable when a POST answers within the two-second budget.

### 6. State goes to CalDAV, not to a protocol of our own

- **Lists:** stay in Nextcloud. todoman only reads a local copy, so eve needs
  vdirsyncer too, not just a todoman config. The laptop's vdirsyncer gets its
  password from `rbw`, which needs an unlocked vault; eve needs an app
  password from the secret bunker instead.
- **Sync on write:** the laptop syncs every 15 minutes today, so milk added by
  voice shows up in the kitchen up to 15 minutes late. Every node syncs right
  after it writes and before it reads a list aloud; on eve that is a local
  call.
- **Reminders:** each one becomes a VTODO with a due time in a "Reminders"
  list. Every node arms a local timer for what it sees, rings, and marks the
  item done. A node that was offline may ring a second time; that is the
  accepted cost of never missing one.
- **Short reminders need a nudge:** "in five minutes" set in the kitchen would
  not reach the laptop through a 15-minute sync. The node that sets one tells
  its connected peers to sync now. CalDAV stays the record; the link only
  makes it quick.
- **Countdown timer:** stays where it was set. It is short-lived and tied to
  the room you are in.
- **Quick notes:** `inbox.md` is a local file. Either it becomes a list like
  the others or it stays laptop-only.

The laptop's copy is also its outbox: vdirsyncer holds changes until eve is
reachable.

### 7. Ringing reaches every mouth

A due reminder is spoken on the laptop if it is up and sent as a web push
through missioncontrol, which already pushes the daily digest. The first
acknowledgement marks it done for all.

### 8. The web front

- **First:** a text box on missioncontrol that sends `heard` to eve's brain
  and shows title, body and speech. Paired devices only, as for the rest of
  the app.
- **Later:** push-to-talk, with no server code of its own. The page posts
  the recording to `/transcribe`, the text to the brain, and the reply's
  speech to `/speak`, then plays what comes back. nginx puts all three behind
  the same host and the same device check.
- **Audio format:** the Rust side reads WAV today. The page records raw
  samples and posts 16 kHz mono WAV, so browsers' differing codecs do not
  matter and eve needs no ffmpeg. Not tried on the tablet's Firefox 68.
- **Reminders:** `voice-assistant --say` from a timer becomes a POST to
  `/say`, the same call a peer uses to make another machine speak.

### 9. Wake word in the browser

missioncontrol gets an assistant button. On the kitchen tablet, which is
always on and always shows the page, the wake word can run in the page itself
as WebAssembly, so nobody has to touch it with wet hands.

- **What has to be ported:** three pieces. The feature frontend
  (`csrc/frontend_shim.cc`, the TFLite micro frontend and kissfft) is plain
  C and C++. The detection logic in `src/wakeword.rs` is plain Rust. The
  TFLite interpreter is the hard one: it is a prebuilt library from
  <https://github.com/tphakala/tflite_c> and has to be built for WebAssembly.
- **Nobody seems to have done this.** A search on GitHub found no
  microWakeWord port for the browser. Ways to get the interpreter, cheapest
  first: build TFLite Micro with emscripten; turn the one model into plain C
  with <https://github.com/cpetig/tflite_micro_compiler>; write the model's
  few layer types by hand in Rust.
- **The existing alternative does not fit:**
  <https://github.com/dnavarrom/openwakeword_wasm> runs openWakeWord in the
  page through onnxruntime-web. It is a different, heavier model and is
  written for current Chrome, so it is unlikely to run on the tablet.
- **Why it should be fast enough:** microWakeWord models are made for ESP32
  microcontrollers.
- **Audio never leaves the page until the word is heard.** After that the
  page records and posts to `/transcribe` as with the button.
- **End of speech:** the laptop uses the silero model for that, which is much
  heavier. The page starts with a simple loudness check and a time limit.
- **Limits:** the microphone only runs while the page is open and visible,
  and phones stop it when the screen locks. This is for the tablet; phones
  keep the button.
- **The tablet:** Firefox 68 is the last Firefox for Android 4.3.
  AudioWorklet arrived in Firefox 76, so capture uses the older
  ScriptProcessor interface there.
- **Not verified:** that any of the three interpreter routes runs these
  models, and that Firefox 68 lets a page hold the microphone for hours.

### 10. Where and when a request comes from

eve's clock is UTC and its address is in a data centre. Several skills ask the
machine they run on:

- **Weather** without a place lets wttr.in guess from the caller's address,
  which on eve is not the kitchen.
- **Meetings, notes and reminders** call `date` and `timedatectl`.
- **Travel** starts from `~/.config/voice-assistant/home`, which eve lacks.

The `heard` message already carries the client's local time. It gains the
client's time zone and place, the brain on eve gets a home of its own for web
origins, and skills take both from the request instead of the host.

### 11. What a remote origin may not do

eve is public and the brain runs programs. Commands that power off, suspend,
destroy or control a session never run for an origin other than the machine's
own microphone, whatever the capabilities say. `run` uses no shell and typed
text only reaches programs through templates; that stays a rule.

## Steps

Each step ships alone and leaves the laptop working as it does today.

1. **Needs and capabilities, no network.** `:needs`, the probes, the
   effects-versus-needs test, and the "can't do that here" reply.
2. **Conversation per origin.** Protocol version 2 with an `origin` field;
   the Rust side sends its own.
3. **Brain on eve with the HTTP listener.** A NixOS module with its own
   user, the missing tools (todoman, vdirsyncer, khal, khard and numbat are
   not installed there; kagi-search, gmaps-cli and calendar-cli are), an app
   password for Nextcloud, time zone and place taken from the request, and
   the nginx location in front of the socket. Checked with `curl`.
4. **Text box on missioncontrol**, as a plain client of that listener.
5. **Relay between the brains**, including the command hash in `hello`, the
   laptop's open stream, follow-up routing and the remote-origin deny list.
6. **Reminders in CalDAV**, with sync on write, the nudge to peers and
   ringing over speech and web push.
7. **Audio over HTTP.** `/transcribe`, `/speak` and `/say` on the Rust side,
   the ears moved to the brain's HTTP socket, then push-to-talk in the
   browser.
8. **Wake word in the page**, tried first as a spike on the tablet itself,
   because the open risks are all there.
9. **TV from eve**, once the router forwards and the TV has accepted eve's
   adb key.

Steps 1 to 4 already give a usable assistant in the kitchen. Steps 5 and 6 are
the federation proper.

## How others did it

All three are hub and satellite: the satellite hears and speaks, one hub
understands and acts. None lets a satellite act alone when the hub is away,
which is the part this plan changes. The last point is my reading; the search
found no document that states the offline behaviour outright.

- **Rhasspy 2.5:** separate services over MQTT (Hermes), each message tagged
  with a site id; the base handles intents for its satellites.
  <https://rhasspy.readthedocs.io/en/latest/services/>
- **Wyoming and Home Assistant Assist:** the satellite streams audio to the
  pipeline in Home Assistant; wake word can run locally.
  <https://github.com/rhasspy/wyoming-satellite>
- **HiveMind for OpenVoiceOS:** three satellite weights, from microphone only
  to a full local audio stack that sends text; hubs can be nested.
  <https://jarbashivemind.github.io/HiveMind-community-docs/about/>

What is worth taking: the origin tag on every message (Rhasspy's site id) and
sending text instead of audio between machines (HiveMind's voice satellite).

## Open questions

0. **English only:** settled. The household writes its lists in English.

1. **One shopping list:** which of the two becomes the list, the Nextcloud
   one the assistant uses or the stalwart one missioncontrol uses? Until that
   is settled, voice and kitchen keep separate lists. For eve's brain to
   reach either, the secret bunker has to hand it a password: for stalwart
   that is `caldav-password@missioncontrol` shared with the new unit in
   `machines/eve/secrets.nix`, which needs the admin key.
1. **Kitchen timer:** the countdown is a noctalia plugin and reminders are
   systemd user timers, so neither exists on eve. A timer that rings on the
   tablet would have to live in missioncontrol, which can already push.
1. **Reminders as VTODOs:** is a visible "Reminders" list in Nextcloud
   acceptable, and may the phone's own calendar app ring for them too?
2. **Mail on eve:** build a notmuch index there, or keep mail a laptop
   capability that is relayed?
3. **Which keys go to eve:** kagi, maps, calendar write access. eve is the
   exposed machine, so read-only tokens where the service offers them.
4. **Household or personal:** the web front would let everyone with a paired
   device add to your personal todo list and read your calendar. Probably the
   web origin should only see the shared lists.
5. **The tablet:** Firefox 68 on Android 4.3 may not record audio. Not
   checked; the text box does not depend on it.
6. **Browser recording format:** Safari before 18.4 records MP4/AAC only,
   newer ones and Firefox WebM/Opus. The plan avoids both by posting WAV; if
   that proves too heavy on a phone, the server has to decode both instead.
   <https://webkit.org/blog/11353/mediarecorder-api/>

import { div, View } from "gpui-kit";
import { h_flex, v_flex } from "gpui-base";
import {
  closeOverlay,
  focused,
  hc,
  nextCommand,
  panes,
  props,
  run,
  setShared,
  shared,
  spaces,
  theme,
} from "herdr";

// Mirrors the prefix table of ~/.config/herdr/config.toml (itself a port of
// ~/.tmux.conf), so k closes a pane instead of moving focus; the arrows
// move focus.
const REPEAT_MS = 500;
// Handled here rather than by an app command.
const LAST_SPACE = "@last-space";
const LAST_TAB = "@last-tab";
const LAST_PANE = "@last-pane";
const NEXT_PANE = "@next-pane";
const SWAP_PREV = "@swap-prev";
const SWAP_NEXT = "@swap-next";
const POPUP = "@popup";
// The two spaces, tabs and panes most recently seen when the prefix was
// pressed, newest first. Every prefix action passes through here, so this
// is enough to find the one to go back to.
const SEEN = "tmux-prefix.spaces";
const SEEN_TAB = "tmux-prefix.tabs";
const SEEN_PANE = "tmux-prefix.panes";

function remember(key, id) {
  const seen = shared(key) ?? [];
  if (id && seen[0] !== id) setShared(key, [id, seen[0]]);
}

// Panes of the focused tab in layout order, and the focused one's index.
function tabPanes() {
  const tab = focused()?.tab;
  const list = panes().filter((p) => p.tab === tab);
  return [list, list.findIndex((p) => p.focused)];
}
const BINDINGS = [
  ["c", "New tab", "tab.new"],
  ["C", "New space", "space.new"],
  ['"', "Split down", "pane.split", { direction: "down" }],
  ["-", "Split down", "pane.split", { direction: "down" }],
  ["%", "Split right", "pane.split", { direction: "right" }],
  ["v", "Split right", "pane.split", { direction: "right" }],
  ["x", "Close pane", "pane.close"],
  ["k", "Close pane", "pane.close"],
  ["&", "Close tab", "tab.close"],
  ["z", "Zoom pane", "pane.zoom"],
  [";", "Last pane", LAST_PANE],
  ["o", "Next pane", NEXT_PANE, {}, true],
  ["{", "Swap with previous pane", SWAP_PREV, {}, true],
  ["}", "Swap with next pane", SWAP_NEXT, {}, true],
  ["l", "Last tab", LAST_TAB],
  [" ", "Next layout", "layout.switch"],
  [":", "Command palette", "app.palette"],
  ["]", "Paste", "terminal.paste"],
  ["t", "Scratch shell", POPUP, { argv: [] }],
  ["R", "Review (tuicr)", POPUP, {
    argv: ["sh", "-c", "tuicr --no-update-check -w || tuicr --no-update-check"],
  }],
  ["n", "Next tab", "tab.next", {}, true],
  ["p", "Previous tab", "tab.prev", {}, true],
  [")", "Next space", "space.next", {}, true],
  ["(", "Previous space", "space.prev", {}, true],
  ["s", "Projects", "mod.open", { name: "sesh" }],
  ["S", "Sort tabs into spaces", "mod.open", { name: "autospace" }],
  ["L", "Last space", LAST_SPACE],
  ["w", "Tabs", "mod.open", { name: "picker" }],
  ["f", "Pluck", "mod.open", { name: "pluck" }],
  ["[", "Copy mode", "mod.open", { name: "copy-mode" }],
  [",", "Settings", "app.settings"],
  ["$", "Rename space", "space.rename"],
  // The closest thing to detach: terminals keep running in herdr-core.
  ["d", "Close window", "window.close"],
  ["left", "Focus left", "pane.go", { direction: "left" }, true],
  ["down", "Focus down", "pane.go", { direction: "down" }, true],
  ["up", "Focus up", "pane.go", { direction: "up" }, true],
  ["right", "Focus right", "pane.go", { direction: "right" }, true],
  ...Array.from(
    { length: 10 },
    (
      _,
      i,
    ) => [String(i), `Tab ${i === 0 ? 10 : i}`, "tab.select", {
      index: i === 0 ? 10 : i,
    }],
  ),
];

function forwardKey(e, key) {
  if (
    ["enter", "tab", "backspace", "left", "right", "up", "down", "space"]
      .includes(e.key)
  ) return e.key;
  if (key === " ") return "space";
  if (/^[A-Z]$/.test(key)) return `shift+${key.toLowerCase()}`;
  if (
    key.length === 1 &&
    "abcdefghijklmnopqrstuvwxyz0123456789`\\[],=-.';/".includes(key)
  ) return key === "\\" ? "backslash" : key;
  return null;
}

export default class TmuxPrefix extends View {
  init(_props, cx) {
    this.handle = cx.focus_handle();
    this.handle.focus();
    this.repeat = false;
    this.generation = 0;
    this.all = false;
    const here = focused();
    remember(SEEN, here?.space);
    remember(SEEN_TAB, here?.tab);
    remember(SEEN_PANE, here?.pane);
    // The mod-specific key binding beats the global opener while we're open.
    cx.spawn(async (cx) => {
      for (;;) {
        await nextCommand();
        this.sendPrefix(cx);
      }
    });
  }

  dismiss() {
    closeOverlay(props().overlay);
  }

  send(key, cx) {
    this.generation++;
    const terminal = focused()?.terminal;
    if (!terminal) return this.dismiss();
    // hc starts its subprocess at the call, before closing cancels this view's tasks.
    const pending = hc(["keys", terminal, key]);
    cx.spawn(async () => {
      const result = await pending;
      if (result.code !== 0) console.log(`tmux-prefix: ${result.stderr}`);
    });
    this.dismiss();
  }

  // A throwaway terminal peeking over the tab, like tmux's display-popup.
  popup(argv, cx) {
    this.generation++;
    const args = ["run", "--bg", "--json", "--rm", "--no-parent"];
    const cwd = focused()?.cwd;
    if (cwd) args.push("--cwd", cwd);
    const pending = hc([...args, ...argv]);
    cx.spawn(async () => {
      const result = await pending;
      if (result.code !== 0) console.log(`tmux-prefix: ${result.stderr}`);
      else {run("terminal.peek", {
          terminal: JSON.parse(result.stdout).address,
        });}
      this.dismiss();
    });
  }

  // Runs a binding's command; false when there is nothing to do.
  act(command, args, cx) {
    const last = (key) => (shared(key) ?? [])[1];
    const [list, i] = tabPanes();
    const step = (by) => list[(i + by + list.length) % list.length]?.pane;
    switch (command) {
      case LAST_SPACE: {
        const id = last(SEEN);
        if (spaces().some((s) => s.id === id)) run("space.select", { id });
        return;
      }
      case LAST_TAB: {
        const id = last(SEEN_TAB);
        if (spaces().some((s) => s.tabs.some((t) => t.id === id))) {
          run("tab.select", { id });
        }
        return;
      }
      case LAST_PANE: {
        const pane = last(SEEN_PANE);
        if (list.some((p) => p.pane === pane)) run("pane.focus", { pane });
        return;
      }
      case NEXT_PANE:
        if (list.length > 1) run("pane.focus", { pane: step(1) });
        return;
      case SWAP_PREV:
      case SWAP_NEXT:
        if (list.length > 1 && i >= 0) {
          run("pane.swap", { target: step(command === SWAP_NEXT ? 1 : -1) });
        }
        return;
      case POPUP:
        return this.popup(args.argv, cx);
      default:
        run(command, args);
    }
  }

  sendPrefix(cx) {
    this.send("ctrl+space", cx);
  }

  key(e, cx) {
    cx.stop_propagation();
    const m = e.modifiers;
    if (e.key === "escape") return this.dismiss();
    if (m.control && e.key === "space") return this.sendPrefix(cx);
    const plain = !m.control && !m.alt && !m.platform;
    const key = plain
      ? (e.key_char ??
        (m.shift && e.key.length === 1 ? e.key.toUpperCase() : e.key))
      : e.key;
    if (plain && key === "?") {
      this.all = !this.all;
      this.repeat = false;
      this.generation++;
      cx.notify();
      return;
    }
    const binding = plain && BINDINGS.find((b) => b[0] === key);
    if (!binding) {
      const forwarded = this.repeat && plain && forwardKey(e, key);
      if (forwarded) return this.send(forwarded, cx);
      return this.dismiss();
    }
    const [, , command, args = {}, repeatable = false] = binding;
    // The popup closes itself once its terminal exists.
    if (!repeatable && command !== POPUP) this.dismiss();
    this.act(command, args, cx);
    if (repeatable) {
      this.repeat = true;
      const generation = ++this.generation;
      cx.timer.after(REPEAT_MS, () => {
        if (this.generation === generation) this.dismiss();
      });
      cx.notify();
    }
  }

  render() {
    const t = theme();
    const rows = this.all
      ? BINDINGS
      : BINDINGS.filter(([key]) =>
        !["left", "right", "up", "down"].includes(key) && !/^\d$/.test(key)
      );
    return v_flex().id("tmux-prefix").track_focus(this.handle)
      .on_key_down((e, cx) => this.key(e, cx))
      .p(14).gap(8).bg(t.popover).text_color(t.foreground).text_size(12)
      .child(
        h_flex().justify_between().child(
          div().font_semibold().child(
            this.repeat
              ? `Repeat · ${REPEAT_MS} ms`
              : "Ctrl+Space · waiting for a key",
          ),
        )
          .child(
            div().text_color(t.muted).child("Esc cancel · ^Space send prefix"),
          ),
      )
      .child(
        v_flex().h(280).min_h(0).overflow_y_scrollbar().children(
          rows.map(([key, label, , , repeatable]) =>
            h_flex().h(20).flex_none().items_center().gap(12).child(
              div().w(40).text_color(t.accent).child(
                key === " " ? "space" : key,
              ),
            )
              .child(div().flex_1().child(label)).child(
                div().text_color(t.dim).child(repeatable ? "repeat" : ""),
              )
          ),
        ),
      )
      .child(
        div().text_color(t.muted).child(
          "0–9 tabs (0 = 10) · arrows focus · ? all bindings",
        ),
      );
  }
}

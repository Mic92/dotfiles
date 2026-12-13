// Sort tabs into the space of the project they are in, creating spaces as
// needed. Port of the herdr-autospace TUI plugin.
//
// Herdr has no command to move a tab between spaces, but it gives any
// pane-less terminal labelled herdr.space/herdr.tab a pane there. So a move
// parks each terminal and relabels it; splits within the tab are not kept.

import { div, View } from "gpui-kit";
import {
  checking,
  closeOverlay,
  exec,
  focused,
  hc,
  home,
  notify,
  panes,
  props,
  run,
  spaces,
} from "herdr";
import { plan } from "./plan.js";

const TIMEOUT_MS = 5000;

const newId = (prefix) =>
  prefix +
  Array.from(
    { length: 32 },
    () => Math.floor(Math.random() * 16).toString(16),
  ).join("");

async function until(cx, done) {
  for (let waited = 0; !done(); waited += 50) {
    if (waited >= TIMEOUT_MS) throw new Error("timed out");
    await cx.sleep(50);
  }
}

async function toplevels(cwds) {
  const tops = {};
  await Promise.all(cwds.map(async (cwd) => {
    try {
      const r = await exec("git", ["-C", cwd, "rev-parse", "--show-toplevel"]);
      if (r.code === 0) tops[cwd] = r.stdout.trim();
    } catch {
      // No git or folder gone: the folder itself is the project.
    }
  }));
  return tops;
}

async function move(cx, m, space) {
  const tab = newId("tb");
  // One at a time, so the panes join the new tab in their old order.
  for (const terminal of m.terminals) {
    const paneOf = () => panes().find((p) => p.terminal === terminal);
    run("terminal.park", { terminal });
    // Park clears the labels before its pane goes: label too early and it
    // would undo the move.
    await until(cx, () => !paneOf());
    const r = await hc([
      "label",
      terminal,
      `herdr.space=${space}`,
      `herdr.tab=${tab}`,
    ]);
    if (r.code !== 0) throw new Error(r.stderr.trim());
    await until(cx, () => paneOf()?.tab === tab);
  }
  if (m.name) run("tab.rename", { id: tab, name: m.name });
  return tab;
}

export default class Autospace extends View {
  init(_props, cx) {
    if (checking()) return;
    cx.spawn(async (cx) => {
      try {
        await this.sort(cx);
      } catch (e) {
        notify({ title: "Sorting tabs failed", body: `${e}`, level: "error" });
      }
      closeOverlay(props().overlay);
    });
  }

  async sort(cx) {
    const all = panes();
    const tops = await toplevels([
      ...new Set(all.map((p) => p.cwd).filter(Boolean)),
    ]);
    const moves = plan({ spaces: spaces(), panes: all, tops, home: home() });
    const shown = focused()?.tab;
    const created = {};
    const failed = [];
    for (const m of moves) {
      const space = m.space ?? (created[m.project] ??= newId("sp"));
      try {
        const tab = await move(cx, m, space);
        if (m.tab === shown) {
          run("space.select", { id: space });
          run("tab.select", { id: tab });
        }
      } catch (e) {
        failed.push(`${m.project}: ${e.message}`);
      }
    }
    if (failed.length) throw new Error(failed.join("\n"));
    notify({
      title: moves.length
        ? `Moved ${moves.length} tab${moves.length > 1 ? "s" : ""}`
        : "Tabs are already sorted",
      body: [...new Set(moves.map((m) => m.project))].join(", "),
      timeout: 2500,
    });
  }

  render() {
    return div().id("autospace").w(0).h(0);
  }
}

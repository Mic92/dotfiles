import assert from "node:assert/strict";
import test from "node:test";
import { plan, projectName } from "./plan.js";

const HOME = "/home/me";

const space = (id, name, tabs, extra = {}) => ({
  id,
  name,
  machine: null,
  tabs: tabs.map(([tab, tabName]) => ({
    id: tab,
    name: tabName ?? "1",
    named: tabName !== undefined,
  })),
  ...extra,
});
const pane = (tab, terminal, cwd) => ({ tab, terminal, cwd });

test("names a project like the app names an unnamed space", () => {
  assert.equal(projectName("/home/me/git/nixpkgs/", HOME), "nixpkgs");
  assert.equal(projectName("/home/me", HOME), "~");
  assert.equal(projectName("/", HOME), "/");
});

test("moves tabs to the space named after their repo", () => {
  const moves = plan({
    spaces: [
      space("sp1", "dotfiles", [["tb1"], ["tb2", "fix ci"]]),
      space("sp2", "nixpkgs", [["tb3"]]),
    ],
    panes: [
      pane("tb1", "t1", "/home/me/dotfiles/pkgs"),
      pane("tb2", "t2", "/home/me/git/nixpkgs"),
      pane("tb2", "t3", "/tmp"),
      pane("tb3", "t4", "/home/me/git/nixpkgs/lib"),
    ],
    tops: {
      "/home/me/dotfiles/pkgs": "/home/me/dotfiles",
      "/home/me/git/nixpkgs/lib": "/home/me/git/nixpkgs",
    },
    home: HOME,
  });
  assert.deepEqual(moves, [{
    tab: "tb2",
    name: "fix ci",
    terminals: ["t2", "t3"],
    project: "nixpkgs",
    space: "sp2",
  }]);
});

test("a project without a space gets a new one", () => {
  const moves = plan({
    spaces: [space("sp1", "dotfiles", [["tb1"], ["tb2"], ["tb3"]])],
    panes: [
      pane("tb1", "t1", "/home/me/dotfiles"),
      pane("tb2", "t2", "/home/me/git/nix"),
      pane("tb3", "t3", "/home/me/git/nix"),
    ],
    tops: {},
    home: HOME,
  });
  assert.deepEqual(moves.map((m) => [m.tab, m.project, m.space, m.name]), [
    ["tb2", "nix", null, null],
    ["tb3", "nix", null, null],
  ]);
});

test("leaves alone what it cannot move whole", () => {
  const moves = plan({
    spaces: [
      space("sp1", "dotfiles", [["tb1"], ["tb2"]]),
      space("vps/sp2", "dotfiles", [["vps/tb3"]], { machine: "vps" }),
    ],
    panes: [
      // A mod pane would stay behind and keep the tab open.
      pane("tb1", "t1", "/home/me/git/nix"),
      { tab: "tb1", terminal: null, mod: "board", cwd: null },
      // Folder not read yet.
      pane("tb2", "t2", null),
      pane("vps/tb3", "vps/t3", "/srv/nix"),
    ],
    tops: {},
    home: HOME,
  });
  assert.deepEqual(moves, []);
});

test("does not pick another machine's space as the target", () => {
  const moves = plan({
    spaces: [
      space("vps/sp2", "nix", [], { machine: "vps" }),
      space("sp1", "dotfiles", [["tb1"]]),
    ],
    panes: [pane("tb1", "t1", "/home/me/git/nix")],
    tops: {},
    home: HOME,
  });
  assert.equal(moves[0].space, null);
});

test("merges spaces that ended up with the same name", () => {
  const moves = plan({
    spaces: [
      space("sp1", "dotfiles", [["tb1"]]),
      space("sp2", "dotfiles", [["tb2"]]),
    ],
    panes: [
      pane("tb1", "t1", "/home/me/dotfiles"),
      pane("tb2", "t2", "/home/me/dotfiles"),
    ],
    tops: {},
    home: HOME,
  });
  assert.deepEqual(moves.map((m) => [m.tab, m.space]), [["tb2", "sp1"]]);
});

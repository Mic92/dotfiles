// Which tabs belong in another space. Kept free of host calls so it runs
// under node's test runner.

// Must match how Herdr names an unnamed space (folder_name in its model.rs),
// or tabs would be moved out of spaces that already are their project's.
export function projectName(top, home) {
  const path = top.replace(/\/+$/, "");
  if (path === home.replace(/\/+$/, "")) return "~";
  return path.split("/").filter(Boolean).pop() ?? "/";
}

// `tops` maps a folder to its git toplevel; folders outside git are absent.
export function plan({ spaces, panes, tops, home }) {
  const local = spaces.filter((s) => !s.machine);
  const byName = new Map();
  for (const s of local) if (!byName.has(s.name)) byName.set(s.name, s.id);

  const moves = [];
  for (const space of local) {
    for (const tab of space.tabs) {
      const inTab = panes.filter((p) => p.tab === tab.id);
      // Herdr names a space after its first terminal, so that one decides.
      const cwd = inTab[0]?.cwd;
      if (!cwd || inTab.some((p) => !p.terminal)) continue;
      const project = projectName(tops[cwd] ?? cwd, home);
      const target = byName.get(project) ?? null;
      if (target === space.id) continue;
      moves.push({
        tab: tab.id,
        name: tab.named ? tab.name : null,
        terminals: inTab.map((p) => p.terminal),
        project,
        space: target,
      });
    }
  }
  return moves;
}

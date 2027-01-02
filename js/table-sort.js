// Adds client-side sorting to directory and stat tables.
const ledgerSorts = new WeakMap();

// A legacy season total and its team splits move together, even before the API responds.
function ledgerRowGroups(rows) {
  const groups = [];
  for (const row of rows) {
    if (row.dataset.groupRole === "detail") {
      const group = groups.at(-1);
      if (!row.dataset.group || group?.[0].dataset.groupRole !== "total" ||
          group[0].dataset.group !== row.dataset.group) throw new Error("Unmatched team split");
      group.push(row);
    } else {
      groups.push([row]);
    }
  }
  return groups;
}

document.addEventListener("DOMContentLoaded", () => {
  // Find all sortable tables on the page.
  const tables = document.querySelectorAll(".sortable-table");

  const parseValue = (text, type) => {
    // Parse text values into sortable text or numeric values.
    const value = text.trim();

    if (type === "number") {
      if (value === "" || value === "Unknown") return Number.NEGATIVE_INFINITY;
      const normalized = value.startsWith(".") ? `0${value}` : value;
      const parsed = Number.parseFloat(normalized.replace(/,/g, ""));
      return Number.isNaN(parsed) ? Number.NEGATIVE_INFINITY : parsed;
    }

    return value.toLowerCase();
  };

  tables.forEach((table) => {
    // Table-specific sort controls and row store.
    const headers = table.querySelectorAll("thead th");
    const tbody = table.querySelector("tbody");
    if (!tbody) return;

    headers.forEach((header, index) => {
      header.addEventListener("click", () => {
        // Sort the table by the clicked header.
        const currentDirection = header.classList.contains("sort-asc")
          ? "asc"
          : header.classList.contains("sort-desc")
            ? "desc"
            : "";
        const nextDirection = currentDirection === "asc" ? "desc" : "asc";
        const type = header.dataset.sortType || "text";
        const groups = ledgerRowGroups(tbody.rows);

        headers.forEach((otherHeader) => {
          otherHeader.classList.remove("sort-asc", "sort-desc");
        });

        const compare = ([a], [b]) => {
          const aValue = parseValue(a.cells[index]?.textContent || "", type);
          const bValue = parseValue(b.cells[index]?.textContent || "", type);

          if (aValue < bValue) return nextDirection === "asc" ? -1 : 1;
          if (aValue > bValue) return nextDirection === "asc" ? 1 : -1;
          return 0;
        };

        ledgerSorts.set(table, compare);
        groups.sort(compare);
        header.classList.add(nextDirection === "asc" ? "sort-asc" : "sort-desc");
        tbody.append(...groups.flat());
      });
    });
  });
});

// Shared by player tables, career fWAR and the homepage's featured players.
const ledgerHeaders = {
  bat: "Year Team Age G PA AB H HR RBI R SB BA OBP SLG OPS fWAR",
  pit: "Year Team Age G GS W L SV IP H BB SO ERA WHIP fWAR",
  legacy: "Year Team G GS W L ERA SV IP ER WHIP"
};

function validateLedgerTable(data) {
  const numeric = value => typeof value === "string" && /^-?\d*\.?\d+$/.test(value);
  const offset = data.layout === "legacy" ? 2 : 3;
  if (!Array.isArray(data.headers) ||
      JSON.stringify(data.headers) !== JSON.stringify(ledgerHeaders[data.layout]?.split(" ")) ||
      !Array.isArray(data.rows) || !data.rows.length ||
      !Array.isArray(data.totals) || data.totals.length !== data.headers.length - offset ||
      !data.totals.every(numeric)) {
    throw new Error("Incomplete table");
  }
  let last = "";
  for (const values of data.rows) {
    if (!Array.isArray(values) || values.length !== data.headers.length ||
        typeof values[0] !== "string" || !/^\d{4}$/.test(values[0]) || values[0] <= last ||
        typeof values[1] !== "string" || !/^(?:[A-Z0-9]{2,4}|[2-9] Tms)$/.test(values[1]) ||
        !values.slice(2).every(value => value === null || numeric(value))) {
      throw new Error("Invalid season");
    }
    last = values[0];
  }
}

function ledgerApiOrigin() {
  if (location.protocol !== "http:" && location.protocol !== "https:") {
    throw new Error("Offline page");
  }
  const configured = globalThis.HALL_LEDGER_API_ORIGIN;
  if (configured === "" && ["localhost", "127.0.0.1"].includes(location.hostname)) return "";
  if (typeof configured !== "string" || !configured) throw new Error("No API configured");
  const url = new URL(configured);
  // Compare the whole value to reject userinfo, paths (including /..), queries and fragments.
  if (url.protocol !== "https:" || (configured !== url.origin && configured !== url.origin + "/")) {
    throw new Error("Expected a public HTTPS origin");
  }
  return url.origin;
}

async function readLedgerTables(page) {
  if (!/^(?:active-|milestone-|retired-)?players\/[a-z0-9]+$/.test(page)) {
    throw new Error("Invalid profile path");
  }
  // Keep the static view usable while the hosted API wakes up. One request per profile.
  const response = await fetch(ledgerApiOrigin() + "/api/tables/" + page, {
    method: "GET", cache: "no-store", credentials: "omit", redirect: "error",
    headers: { Accept: "application/json" }, referrerPolicy: "no-referrer", signal: AbortSignal.timeout(100_000)
  });
  if (!response.ok) throw new Error("Stats unavailable");
  const data = await response.json();
  if (data.page !== page || typeof data.version !== "string" || !data.version.trim() ||
      !Array.isArray(data.tables) || !data.tables.length ||
      new Set(data.tables.map(table => table.layout)).size !== data.tables.length) {
    throw new Error("Unexpected profile");
  }
  data.tables.forEach(validateLedgerTable);
  return data;
}

function hitClubEligible(tables) {
  const batting = tables.find(table => table.layout === "bat");
  if (!batting) return false;
  const column = batting.headers.indexOf("H");
  // The career footer spans Year, Team and Age.
  const hits = batting.totals[column - 3];
  return column >= 3 && /^\d+$/.test(hits) && Number(hits) >= 3000;
}

function syncHitClub(tables) {
  const side = document.querySelector(".player-card-side");
  if (!side?.querySelectorAll) return;
  const label = "3,000 Hit Club";
  const current = Array.from(side.querySelectorAll(".club-chip-title"))
    .find(title => title.textContent === label);
  if (!hitClubEligible(tables)) {
    current?.closest(".club-chip").remove();
    return;
  }
  if (current) return;
  let grid = side.querySelector(".player-club-chip-grid");
  if (!grid) {
    const block = document.createElement("div");
    block.className = "player-club-block";
    grid = document.createElement("div");
    grid.className = "player-club-chip-grid";
    block.append(grid);
    side.append(block);
  }
  const chip = document.createElement("span");
  chip.className = "club-chip";
  const title = document.createElement("span");
  title.className = "club-chip-title";
  title.textContent = label;
  chip.append(title);
  grid.append(chip);
}

function careerLedgerWar(tables) {
  // Both displayed roles contribute. Add integer tenths to avoid decimal drift.
  let tenths = 0;
  for (const table of tables) {
    const value = table.totals.at(-1);
    if (table.headers.at(-1) !== "fWAR" || !/^-?\d+\.\d$/.test(value)) {
      throw new Error("Missing career fWAR");
    }
    tenths += Number(value.replace(".", ""));
    if (!Number.isSafeInteger(tenths)) throw new Error("Invalid career fWAR");
  }
  return (tenths / 10).toFixed(1);
}

function checkLedgerSplits(data, values, [total, ...details]) {
  const clubs = new Set(details.map(row => row.cells[1].textContent));
  if (data.layout !== "legacy" || total.cells[1].textContent !== "TOT" ||
      details.length < 2 || clubs.size !== details.length || values[1] !== `${clubs.size} Tms` ||
      details.some(row => row.cells[0].textContent !== values[0]) ||
      values.some((value, i) => i >= 2 && (value === null || Number(value) !== Number(total.cells[i].textContent)))) {
    throw new Error("Incompatible season total");
  }
  for (const field of ["G", "GS", "W", "L", "SV", "IP", "ER"]) {
    const i = data.headers.indexOf(field);
    const count = row => {
      const text = row.cells[i].textContent;
      if (field !== "IP") return Number(text);
      if (!/^\d+(?:\.[012])?$/.test(text)) throw new Error("Invalid split innings");
      const [whole, outs = "0"] = text.split(".");
      return Number(whole) * 3 + Number(outs);
    };
    if (details.reduce((sum, row) => sum + count(row), 0) !== count(total)) {
      throw new Error("Incomplete team splits");
    }
  }
}

// Leave the static page intact unless every table on it passes validation.
function stageLedgerTable(table, data) {
  const headings = Array.from(table.querySelectorAll("thead th"), th => th.textContent.trim());
  const body = table.tBodies[0];
  const footer = table.tFoot.rows[0];
  const offset = headings.includes("ER") ? 2 : 1;
  const groups = ledgerRowGroups(body.rows);
  const previous = new Map(groups.map(group => [group[0].cells[0].textContent, group]));
  const template = groups.find(([row]) => !row.dataset.groupRole)?.[0];
  if (JSON.stringify(headings) !== JSON.stringify(data.headers) ||
      data.totals.length !== footer.cells.length - offset || previous.size !== groups.length) {
    throw new Error("Table layout changed");
  }
  const rows = data.rows.map(values => {
    const group = previous.get(values[0]);
    previous.delete(values[0]);
    const old = group?.[0];
    if (old?.dataset.groupRole === "total") {
      checkLedgerSplits(data, values, group);
      return group.map(row => row.cloneNode(true));
    }
    const row = (old || template).cloneNode(true);
    values.forEach((value, i) => {
      if (value === null) {
        if (old && ["", "NA"].includes(old.cells[i].textContent)) return;
        throw new Error("Incomplete stats");
      }
      row.cells[i].textContent = value;
    });
    return [row];
  });
  if (previous.size) throw new Error("Missing season");
  const compare = ledgerSorts.get(table);
  if (compare) rows.sort(compare);
  return () => {
    body.replaceChildren(...rows.flat());
    data.totals.forEach((value, i) => { footer.cells[i + offset].textContent = value; });
  };
}

document.addEventListener("DOMContentLoaded", async () => {
  const tables = Array.from(document.querySelectorAll(".season-stats-table"));
  const match = location.pathname.match(/\/((?:active-|milestone-|retired-)?players\/[a-z0-9]+)\.html$/);
  if (!tables.length || !match || location.protocol === "file:") return;
  try {
    const data = await readLedgerTables(match[1]);
    if (data.tables.length !== tables.length) return;
    const apply = tables.map((table, i) => stageLedgerTable(table, data.tables[i]));
    const sidebar = document.querySelector(".player-side-stat-value");
    const war = sidebar && careerLedgerWar(data.tables);
    apply.forEach(commit => commit());
    if (sidebar) sidebar.textContent = war;
    syncHitClub(data.tables);
  } catch {
    // Offline, unavailable or incompatible API. The original HTML remains usable.
  }
});

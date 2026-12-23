export const INITIAL_ROWS = Object.freeze([
  { firm: "A", workers: 1, output: "" },
  { firm: "B", workers: 1, output: "" },
  { firm: "C", workers: 1, output: "" }
]);

function numberOrBlank(value) {
  if (value === null || value === undefined || String(value).trim() === "") return "";
  const number = Number(value);
  return Number.isFinite(number) ? number : "";
}

export function normalizeRows(rows) {
  return rows.map(row => ({
    firm: String(row.firm ?? ""),
    workers: numberOrBlank(row.workers),
    output: numberOrBlank(row.output)
  }));
}

export function chartPoints(rows) {
  return normalizeRows(rows).filter(row => row.firm !== "" && row.workers !== "" && row.output !== "");
}

function escapeCsv(value) {
  const string = String(value ?? "");
  return /[",\n]/.test(string) ? `"${string.replaceAll('"', '""')}"` : string;
}

export function airplanesCsv(rows) {
  return ["Firm,Workers,Planes_produced", ...normalizeRows(rows).map(row => [row.firm, row.workers, row.output].map(escapeCsv).join(","))].join("\n") + "\n";
}

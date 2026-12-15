// Display formatting only (rounding for presentation). No derivations: every
// value formatted here comes from the R-exported contract.
const MINUS = "−";
export const pctSigned = (x) => {
  if (x === null || x === undefined || Number.isNaN(x)) return "n/a";
  const r = Math.round(x * 100);
  return r > 0 ? `+${r}%` : r < 0 ? `${MINUS}${Math.abs(r)}%` : "0%";
};
export const pctPlain = (x) => `${Math.round(Math.abs(x) * 100)}%`;   // "63%" in running text
// Cleared fare tier: values arrive already rounded by R/17 (whole dollars; percent units).
export const money = (x) => "$" + Math.round(x).toLocaleString("en-US");            // whole dollars
export const pctSigned100 = (p) => (p > 0 ? `+${p}%` : p < 0 ? `${MINUS}${Math.abs(p)}%` : "0%"); // whole percent in
export const pct1 = (p) => `${p.toFixed(1)}%`;                                         // one-decimal percent in
export const share = (x) => `${Math.round(x * 100)}%`;                  // share of the average month
export const int = (x) => Math.round(x).toLocaleString("en-US");
export const num = (x) => (Number.isInteger(x) ? x.toLocaleString("en-US") : x.toLocaleString("en-US", { maximumFractionDigits: 1 }));
export const MONTHS = ["January", "February", "March", "April", "May", "June", "July", "August", "September", "October", "November", "December"];
export const MONTHS_ABBR = ["Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"];
export const shortLabel = (l) => l.replace(/\s*\(.*\)$/, "");

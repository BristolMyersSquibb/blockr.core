// srcts/util/util.ts
function isPackageName(name) {
  return typeof name === "string" && /^[A-Za-z][A-Za-z0-9.]*[A-Za-z0-9]$/.test(name);
}

// srcts/ids/index.ts
function idText(x) {
  return x.package === null ? x.id : `${x.id} of ${x.package}`;
}
function isIdRecord(x, nullable = false) {
  if (typeof x !== "object" || x === null || Array.isArray(x)) return false;
  const keys = Object.keys(x);
  if (keys.length !== 2 || !keys.includes("package") || !keys.includes("id")) return false;
  const { package: pkg, id } = x;
  return (pkg === null ? nullable : isPackageName(pkg)) && typeof id === "string" && id !== "";
}
export {
  idText,
  isIdRecord
};

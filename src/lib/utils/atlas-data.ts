import type { TradeRecord } from "$lib/server/trade";

const decimal = new Intl.NumberFormat("en", { maximumFractionDigits: 4 });
const smallDecimal = new Intl.NumberFormat("en", { maximumSignificantDigits: 4 });

export function formatAtlasNumber(value: number | null, missing = "—") {
    if (value === null) return missing;
    // Very small recorded unit prices must remain distinct from a recorded zero.
    return (Math.abs(value) < 0.01 ? smallDecimal : decimal).format(value);
}

export const ledgerColumns = [
    { key: "id", label: "Record" },
    { key: "year", label: "Year" },
    { key: "company", label: "Company" },
    { key: "textile", label: "Recorded name" },
    { key: "origin", label: "Origin" },
    { key: "destination", label: "Destination" },
    { key: "meansOfExchange", label: "Exchange means" },
    { key: "quantity", label: "Quantity" },
    { key: "value", label: "Value (fl.)" },
    { key: "pricePerUnit", label: "Unit price" },
    { key: "source", label: "Source" },
] as const;
export type LedgerColumn = (typeof ledgerColumns)[number]["key"];

export function sortLedger(records: TradeRecord[], key: LedgerColumn, descending = false) {
    return [...records].sort((a, b) => {
        const left = a[key],
            right = b[key];
        const missingLeft = left === null || left === "";
        const missingRight = right === null || right === "";
        if (missingLeft !== missingRight) return missingLeft ? 1 : -1;
        if (missingLeft) return a.id - b.id;
        // Sort measurements within their units; never imply a unit conversion.
        const unitKey = key === "quantity" ? "unit" : key === "pricePerUnit" ? "priceUnit" : null;
        if (unitKey && a[unitKey] !== b[unitKey]) {
            if (!a[unitKey]) return 1;
            if (!b[unitKey]) return -1;
            return a[unitKey].localeCompare(b[unitKey], "en", { numeric: true });
        }
        const order =
            typeof left === "number" && typeof right === "number"
                ? left - right
                : String(left).localeCompare(String(right), "en", { numeric: true });
        return (descending ? -order : order) || a.id - b.id;
    });
}

export function recordedValue(records: TradeRecord[]) {
    const included = records.filter(
        (record) => record.value !== null && Number.isFinite(record.value),
    );
    return {
        value: included.length
            ? included.reduce((total, record) => total + record.value!, 0)
            : null,
        measured: included.length,
        missing: records.length - included.length,
    };
}

export function measurementRows(
    records: TradeRecord[],
    key: "quantity" | "value" | "pricePerUnit",
    unit: string,
    subset: "included" | "missing" | "other",
) {
    return records.filter((record) => {
        const sameUnit =
            key === "value" ||
            (!!unit && (key === "quantity" ? record.unit : record.priceUnit) === unit);
        if (subset === "other") return !sameUnit;
        const measured = record[key] !== null && Number.isFinite(record[key]);
        return sameUnit && (subset === "included" ? measured : !measured);
    });
}

// Optional deployed Cloudflare Worker URL (see /workers/translate-proxy.js).
// Can also be overridden at runtime via window.__hyweTranslateWorkerUrl.
const DEFAULT_TRANSLATE_WORKER_URL = "https://hywe-translate.testingwaters.workers.dev";

function getWorkerUrl() {
    return (typeof window !== 'undefined' && window.__hyweTranslateWorkerUrl) || DEFAULT_TRANSLATE_WORKER_URL;
}

const INDIC_BASES = {
    hi: 0x0900, mr: 0x0900, // Devanagari
    bn: 0x0980,             // Bengali
    pa: 0x0A00,             // Gurmukhi
    gu: 0x0A80,             // Gujarati
    ta: 0x0B80,             // Tamil
    te: 0x0C00,             // Telugu
    kn: 0x0C80,             // Kannada
    ml: 0x0D00              // Malayalam
};

const CONS_MAP = [
    ["chh", 0x1B], ["ksh", 0x15, 0x4D, 0x37], ["kh", 0x16], ["gh", 0x18], ["ng", 0x19],
    ["ch", 0x1A], ["jh", 0x1D], ["th", 0x25], ["dh", 0x27], ["ph", 0x2B], ["bh", 0x2D],
    ["sh", 0x36], ["zh", 0x33],
    ["k", 0x15], ["q", 0x15], ["g", 0x17], ["c", 0x1A], ["j", 0x1C], ["z", 0x1C],
    ["t", 0x24], ["d", 0x26], ["n", 0x28], ["p", 0x2A], ["f", 0x2B], ["b", 0x2C],
    ["m", 0x2E], ["y", 0x2F], ["r", 0x30], ["l", 0x32], ["v", 0x35], ["w", 0x35],
    ["x", 0x15, 0x4D, 0x38], ["s", 0x38], ["h", 0x39]
];

const VOWEL_INDEP = [
    ["aa", 0x06], ["ai", 0x10], ["au", 0x14], ["ee", 0x08], ["ii", 0x08], ["oo", 0x0A], ["uu", 0x0A],
    ["a", 0x05], ["i", 0x07], ["u", 0x09], ["e", 0x0F], ["o", 0x13]
];

const VOWEL_MATRA = [
    ["aa", 0x3E], ["ai", 0x48], ["au", 0x4C], ["ee", 0x40], ["ii", 0x40], ["oo", 0x42], ["uu", 0x42],
    ["a", 0], ["i", 0x3F], ["u", 0x41], ["e", 0x47], ["o", 0x4B]
];

function transliterateWordToIndic(word, base) {
    const s = word.toLowerCase();
    let out = "";
    let i = 0;
    const ch = (off) => String.fromCharCode(base + off);
    while (i < s.length) {
        const cMatch = CONS_MAP.find(([k]) => s.startsWith(k, i));
        if (cMatch) {
            for (let ci = 1; ci < cMatch.length; ci++) out += ch(cMatch[ci]);
            i += cMatch[0].length;
            const vMatch = VOWEL_MATRA.find(([k]) => s.startsWith(k, i));
            if (vMatch) {
                if (vMatch[1] !== 0) out += ch(vMatch[1]);
                i += vMatch[0].length;
            } else if (i < s.length && /[a-z]/.test(s[i])) {
                out += ch(0x4D); // virama
            }
            continue;
        }
        const vInd = VOWEL_INDEP.find(([k]) => s.startsWith(k, i));
        if (vInd) {
            out += ch(vInd[1]);
            i += vInd[0].length;
            continue;
        }
        out += word[i];
        i++;
    }
    return out;
}

function transliterateFallback(orig, translated, targetLang) {
    const base = INDIC_BASES[(targetLang || "").split('-')[0].toLowerCase()];
    if (!base) return translated;
    const cleanOrig = String(orig || "").trim();
    const cleanTr = String(translated || "").trim();
    const source = cleanTr || cleanOrig;
    if (!/[A-Za-z]/.test(source)) return translated;
    // Preserve brand/format/placeholder tokens; transliterate all other Latin words/letters
    const { masked, tokens } = protectTokens(source);
    if (!/[A-Za-z]/.test(masked.replace(/__T\d+__/g, ""))) {
        return source;
    }
    const transliterated = masked.replace(/(__T\d+__)|([A-Za-z]+)/g, (m, tok, word) => {
        if (tok) return tok;
        return transliterateWordToIndic(word, base);
    });
    return restoreTokens(transliterated, tokens);
}

function protectTokens(text) {
    const tokens = [];
    const masked = String(text).replace(/(\{\d+(?::[^}]+)?\}|\bHYWE\b|\bhyWEAVE\b|\bHynteract\b|\b3D\b|\bCSV\b|\bPDF\b)/g, (m) => {
        const idx = tokens.length;
        tokens.push(m);
        return `__T${idx}__`;
    });
    return { masked, tokens };
}

function restoreTokens(text, tokens) {
    return String(text).replace(/__T(\d+)__/g, (_, i) => tokens[Number(i)] ?? "");
}

async function translateEntriesViaBrowserTranslator(targetLang, entries) {
    if (typeof Translator === 'undefined' || typeof Translator.availability !== 'function') return null;
    try {
        const avail = await Translator.availability({ sourceLanguage: 'en', targetLanguage: targetLang });
        if (!avail || avail === 'unavailable') return null;
        const translator = await Translator.create({ sourceLanguage: 'en', targetLanguage: targetLang });
        try {
            const out = {};
            const batchSize = 25;
            for (let i = 0; i < entries.length; i += batchSize) {
                const slice = entries.slice(i, i + batchSize);
                const prepared = slice.map(([k, v]) => ({ k, ...protectTokens(v) }));
                const canBatch = prepared.every(p => !p.masked.includes('\n'));
                let mapped = false;
                if (canBatch) {
                    const res = await translator.translate(prepared.map(p => p.masked).join('\n'));
                    const lines = String(res).split(/\r?\n/);
                    if (lines.length === prepared.length) {
                        for (let j = 0; j < prepared.length; j++) {
                            const rawTr = restoreTokens(lines[j], prepared[j].tokens);
                            out[prepared[j].k] = transliterateFallback(entries[i + j][1], rawTr, targetLang);
                        }
                        mapped = true;
                    }
                }
                if (!mapped) {
                    const singles = await Promise.all(prepared.map(async (p, idx) => {
                        const tr = await translator.translate(p.masked);
                        const rawTr = restoreTokens(tr, p.tokens);
                        return [p.k, transliterateFallback(entries[i + idx][1], rawTr, targetLang)];
                    }));
                    for (const [k, tv] of singles) out[k] = tv;
                }
            }
            if (out["drawer.waggleExchange"]) {
                const tr = out["drawer.waggleExchange"].trim();
                if (tr.toLowerCase() === "waggle exchange" || /^waggle\b/i.test(tr)) {
                    const dataEx = await translator.translate("Data Exchange");
                    out["drawer.waggleExchange"] = transliterateFallback("Data Exchange", dataEx, targetLang);
                }
            }
            return out;
        } finally {
            if (typeof translator.destroy === 'function') translator.destroy();
        }
    } catch (e) {
        console.warn("Browser Translator API failed:", e);
        return null;
    }
}

async function translateEntriesViaWorker(targetLang, entries, sourceLang = "en", masterHash = "") {
    const workerUrl = getWorkerUrl();
    if (!workerUrl) return null;
    try {
        const items = Object.fromEntries(entries);
        const bodyObj = masterHash
            ? { sourceLang, targetLang, masterHash, items }
            : { sourceLang, targetLang, items };
        const res = await fetch(workerUrl, {
            method: 'POST',
            headers: { 'Content-Type': 'application/json' },
            body: JSON.stringify(bodyObj)
        });
        if (!res.ok) {
            console.warn("Translate worker HTTP error:", res.status);
            return null;
        }
        const data = await res.json();
        if (data && data.ok && data.translations) {
            const out = {};
            for (const [k, v] of Object.entries(data.translations)) {
                out[k] = targetLang === "en" ? v : transliterateFallback(items[k], v, targetLang);
            }
            return out;
        }
        return null;
    } catch (e) {
        console.warn("Translate worker request failed:", e);
        return null;
    }
}

export async function translateMapViaWorker(sourceLang, targetLang, itemsObj) {
    if (!itemsObj || typeof itemsObj !== 'object') return null;
    const entries = Object.entries(itemsObj);
    if (entries.length === 0) return {};
    return await translateEntriesViaWorker(targetLang, entries, sourceLang || "en", "");
}

export function isTranslationSupported() {
    const hasTranslator = typeof Translator !== 'undefined' && typeof Translator.availability === 'function';
    return Boolean(hasTranslator || getWorkerUrl());
}

export async function translateMasterUiCatalog(targetLang, masterJson, masterHash) {
    if (!targetLang || targetLang === 'en') return "";
    const storageKey = `hywe_i18n_${targetLang}_${masterHash}_v3`;
    try {
        const cached = localStorage.getItem(storageKey);
        if (cached) {
            const parsed = JSON.parse(cached);
            if (parsed && Object.keys(parsed).length > 0) return cached;
        }
    } catch (_) { }

    let masterObj = {};
    try { masterObj = JSON.parse(masterJson); } catch (_) { return ""; }
    const entries = Object.entries(masterObj);

    const saveCache = (jsonText) => {
        try {
            const prefix = `hywe_i18n_${targetLang}_`;
            for (let i = localStorage.length - 1; i >= 0; i--) {
                const k = localStorage.key(i);
                if (k && k.startsWith(prefix) && k !== storageKey) localStorage.removeItem(k);
            }
            localStorage.setItem(storageKey, jsonText);
        } catch (_) { }
        return jsonText;
    };

    const hasWorker = Boolean(getWorkerUrl());
    let tryBrowserFirst = true;
    if (hasWorker && typeof Translator !== 'undefined' && typeof Translator.availability === 'function') {
        try {
            const avail = await Translator.availability({ sourceLanguage: 'en', targetLanguage: targetLang });
            // If browser model isn't already downloaded ('available'), prefer instant edge-cached Worker
            if (avail !== 'available') tryBrowserFirst = false;
        } catch (_) {
            tryBrowserFirst = false;
        }
    }

    if (tryBrowserFirst) {
        const browserOut = await translateEntriesViaBrowserTranslator(targetLang, entries);
        if (browserOut && Object.keys(browserOut).length > 0) {
            return saveCache(JSON.stringify(browserOut));
        }
    }

    // 2. Cloudflare Worker translation proxy (edge-cached by masterHash, works in all browsers)
    const workerOut = await translateEntriesViaWorker(targetLang, entries, "en", masterHash);
    if (workerOut && Object.keys(workerOut).length > 0) {
        return saveCache(JSON.stringify(workerOut));
    }

    if (!tryBrowserFirst) {
        const browserOut = await translateEntriesViaBrowserTranslator(targetLang, entries);
        if (browserOut && Object.keys(browserOut).length > 0) {
            return saveCache(JSON.stringify(browserOut));
        }
    }

    if (typeof console !== 'undefined') {
        console.info(`Hywe i18n: no browser Translator or Cloudflare Worker configured for "${targetLang}"; keeping English UI.`);
    }
    return "";
}

export async function validateLanguageCode(code) {
    const clean = String(code || "").trim().toLowerCase();
    if (!clean || !/^[a-z]{2,3}(?:-[a-z0-9]{2,8})*$/.test(clean)) {
        return { ok: false, code: "", name: "", error: "Please enter a valid language name or BCP-47 code (e.g. Marathi, ja, pt, nl)." };
    }
    try {
        const canonical = Intl.getCanonicalLocales(clean);
        if (!canonical || canonical.length === 0) {
            return { ok: false, code: "", name: "", error: "Unrecognized language code." };
        }
        const norm = canonical[0];
        const base = norm.split('-')[0];
        let displayName = norm;
        if (typeof Intl !== 'undefined' && typeof Intl.DisplayNames === 'function') {
            const dn = new Intl.DisplayNames(['en'], { type: 'language' });
            const resolved = dn.of(base);
            if (!resolved || resolved.toLowerCase() === base.toLowerCase() || resolved.toLowerCase() === norm.toLowerCase()) {
                return { ok: false, code: "", name: "", error: `"${code}" is not a recognized language.` };
            }
            displayName = resolved;
        }
        if (typeof Translator !== 'undefined' && typeof Translator.availability === 'function') {
            const avail = await Translator.availability({ sourceLanguage: 'en', targetLanguage: base });
            if (!avail || avail === 'unavailable') {
                return { ok: false, code: "", name: "", error: `Browser translation is not available for ${displayName} (${base}).` };
            }
        }
        return { ok: true, code: base, name: displayName, error: "" };
    } catch (_) {
        return { ok: false, code: "", name: "", error: `"${code}" is not a valid language.` };
    }
}

export async function getAvailableLanguagePrompts() {
    const candidates = ["pt", "it", "nl", "ru", "ja", "ko", "zh", "ar", "mr", "bn", "gu", "pa", "tr", "pl", "vi", "th", "id", "uk", "sv", "el"];
    const dnEn = (typeof Intl !== 'undefined' && typeof Intl.DisplayNames === 'function') ? new Intl.DisplayNames(['en'], { type: 'language' }) : null;
    const hasTranslator = typeof Translator !== 'undefined' && typeof Translator.availability === 'function';
    const out = [];
    for (const code of candidates) {
        let ok = !hasTranslator;
        if (hasTranslator) {
            try {
                const avail = await Translator.availability({ sourceLanguage: 'en', targetLanguage: code });
                ok = Boolean(avail && avail !== 'unavailable');
            } catch (_) { ok = false; }
        }
        if (ok) {
            const name = dnEn ? (dnEn.of(code) || code) : code;
            out.push({ code, name });
        }
    }
    return out;
}

/// Translates dynamic runtime text (e.g. Gallery room labels & titles) into targetLang
/// using browser Translator first, then the Cloudflare Worker if configured.
export async function translateDynamicMap(targetLang, itemsJson) {
    if (!targetLang || targetLang === 'en') return itemsJson;
    let obj = {};
    try { obj = JSON.parse(itemsJson); } catch (_) { return itemsJson; }
    const entries = Object.entries(obj);
    if (entries.length === 0) return itemsJson;

    const browserOut = await translateEntriesViaBrowserTranslator(targetLang, entries);
    if (browserOut && Object.keys(browserOut).length > 0) {
        return JSON.stringify(browserOut);
    }

    const workerOut = await translateEntriesViaWorker(targetLang, entries);
    if (workerOut && Object.keys(workerOut).length > 0) {
        return JSON.stringify(workerOut);
    }

    const base = INDIC_BASES[(targetLang || "").split('-')[0].toLowerCase()];
    if (base) {
        const transliterated = {};
        for (const [k, v] of entries) {
            transliterated[k] = transliterateFallback(v, v, targetLang);
        }
        return JSON.stringify(transliterated);
    }

    return itemsJson;
}

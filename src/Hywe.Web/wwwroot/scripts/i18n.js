const DEFAULT_TRANSLATE_WORKER_URL = "https://hywe-translate.testingwaters.workers.dev";

function getWorkerUrl() {
    return (typeof window !== 'undefined' && window.__hyweTranslateWorkerUrl) || DEFAULT_TRANSLATE_WORKER_URL;
}

export function isTranslationSupported() {
    const hasTranslator = typeof Translator !== 'undefined' && typeof Translator.availability === 'function';
    return Boolean(hasTranslator || getWorkerUrl());
}

export async function translateMapViaWorker(sourceLang, targetLang, itemsObj) {
    if (!itemsObj || typeof itemsObj !== 'object') return null;
    const entries = Object.entries(itemsObj);
    if (entries.length === 0) return {};
    const workerUrl = getWorkerUrl();
    if (!workerUrl) return null;
    try {
        const res = await fetch(workerUrl, {
            method: 'POST',
            headers: { 'Content-Type': 'application/json' },
            body: JSON.stringify({ sourceLang: sourceLang || "en", targetLang, items: itemsObj })
        });
        if (!res.ok) return null;
        const data = await res.json();
        return (data && data.ok && data.translations) ? data.translations : null;
    } catch (_) {
        return null;
    }
}

export async function translateViaBrowserTranslator(targetLang, itemsJson) {
    if (typeof Translator === 'undefined' || typeof Translator.availability !== 'function') return "";
    let items;
    try { items = JSON.parse(itemsJson); } catch (_) { return ""; }
    const entries = Object.entries(items);
    if (entries.length === 0) return "";
    try {
        const avail = await Translator.availability({ sourceLanguage: 'en', targetLanguage: targetLang });
        if (!avail || avail === 'unavailable') return "";
        const translator = await Translator.create({ sourceLanguage: 'en', targetLanguage: targetLang });
        try {
            const out = {};
            const singles = await Promise.all(entries.map(async ([k, v]) => [k, await translator.translate(String(v ?? ""))]));
            for (const [k, tv] of singles) out[k] = tv;
            return JSON.stringify(out);
        } finally {
            if (typeof translator.destroy === 'function') translator.destroy();
        }
    } catch (_) {
        return "";
    }
}

export async function validateLanguageCode(code) {
    const clean = String(code || "").trim().toLowerCase();
    if (!clean || !/^[a-z]{2,3}(?:-[a-z0-9]{2,8})*$/.test(clean)) {
        return { ok: false, code: "", name: "", error: "Please enter a valid language name or BCP-47 code (e.g. Marathi, ja, pt, nl)." };
    }
    try {
        const canonical = (typeof Intl !== 'undefined' && typeof Intl.getCanonicalLocales === 'function')
            ? Intl.getCanonicalLocales(clean)
            : [clean];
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
        if (!getWorkerUrl() && typeof Translator !== 'undefined' && typeof Translator.availability === 'function') {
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
    const hasWorker = Boolean(getWorkerUrl());
    const out = [];
    for (const code of candidates) {
        let ok = hasWorker || !hasTranslator;
        if (!ok && hasTranslator) {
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

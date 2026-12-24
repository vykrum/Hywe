/**
 * Cloudflare Worker: HYWE Multilingual Translation Proxyhttps://github.com/vykrum/vykrum.git
 *
 * Translation chain (automatic fallback):
 *   1. Groq API (env.GROQ_API_KEY)     — fast (~1s) architectural & Indic LLM
 *   2. Gemini API (env.GEMINI_API_KEY) — secondary LLM fallback
 *   3. Workers AI (env.AI)             — zero-key built-in fallback (@cf/meta/m2m100-1.2b)
 *
 * Static UI catalog requests (with masterHash) are edge-cached for 30 days via caches.default.
 */

const ALLOWED_ORIGINS = new Set([
    "https://hywe.in",
    "https://www.hywe.in",
    "https://vykrum.github.io"
]);

// Per-isolate memory cache for static UI catalogs (helps even on *.workers.dev where caches.default is a no-op)
const memoryUiCache = new Map();

// Simple per-IP rate limiter for uncached LLM requests (bypassed for localhost and cache hits)
const ipRateMap = new Map();
const RATE_WINDOW_MS = 60 * 1000;
const MAX_UNCACHED_REQ_PER_MIN = 60;

function isRateLimited(request, origin) {
    if (origin && (origin.startsWith("http://localhost:") || origin.startsWith("https://localhost:"))) {
        return false;
    }
    const ip = request.headers.get("CF-Connecting-IP") || request.headers.get("X-Forwarded-For") || "unknown";
    const now = Date.now();
    if (ipRateMap.size > 5000) {
        for (const [k, v] of ipRateMap.entries()) {
            if (now > v.resetAt) ipRateMap.delete(k);
        }
    }
    let rec = ipRateMap.get(ip);
    if (!rec || now > rec.resetAt) {
        rec = { count: 0, resetAt: now + RATE_WINDOW_MS };
        ipRateMap.set(ip, rec);
    }
    rec.count += 1;
    return rec.count > MAX_UNCACHED_REQ_PER_MIN;
}

function isAllowedOrigin(origin) {
    if (!origin) return false;
    if (ALLOWED_ORIGINS.has(origin)) return true;
    return origin.startsWith("http://localhost:") || origin.startsWith("https://localhost:");
}

function corsHeaders(origin) {
    return {
        "Access-Control-Allow-Origin": isAllowedOrigin(origin) ? origin : "https://hywe.in",
        "Access-Control-Allow-Methods": "POST, OPTIONS",
        "Access-Control-Allow-Headers": "Content-Type",
        "Vary": "Origin"
    };
}

function protectTokens(text) {
    const tokens = [];
    const masked = String(text).replace(
        /(\{\d+(?::[^}]+)?\}|\bHYWE\b|\bhyWEAVE\b|\bHynteract\b|\b3D\b|\bCSV\b|\bPDF\b)/g,
        (m) => {
            const idx = tokens.length;
            tokens.push(m);
            return `__T${idx}__`;
        }
    );
    return { masked, tokens };
}

function restoreTokens(text, tokens) {
    return String(text).replace(/__T(\d+)__/g, (_, i) => tokens[Number(i)] ?? "");
}

function buildLlmSystemPrompt(sourceLang, targetLang) {
    return (
        `You are a precise localization translator for HYWE, an architectural spatial-design CAD web app. ` +
        `Translate the JSON object values from "${sourceLang}" to BCP-47 language "${targetLang}".\n` +
        `Rules:\n` +
        `1. Return ONLY a valid JSON object with the exact same keys as the input.\n` +
        `2. Keep every __T0__, __T1__, ... placeholder token completely unchanged.\n` +
        `3. Use concise, natural architectural/CAD terminology in "${targetLang}" (e.g., Boundary = site boundary, Nest = nested sub-level, Elevate = raise level, Flow = spatial circulation).\n` +
        `4. Translate ONLY the literal meaning of each value. Never invent, expand, add commentary, or quote religious, literary, or unrelated text; keep each translation concise and proportional in length to the input.` +
        (targetLang !== "en"
            ? `\n5. For key "drawer.waggleExchange", if "Waggle Exchange" does not translate naturally, translate "Data Exchange" instead.\n6. Never leave English/Latin words untranslated in non-Latin scripts (except __T...__ tokens); transliterate personal/author names (including key "author") into the target script.`
            : "")
    );
}

function prepareBatch(entries) {
    const maskedItems = {};
    const tokenMap = {};
    for (const [k, v] of entries) {
        const { masked, tokens } = protectTokens(v);
        maskedItems[k] = masked;
        tokenMap[k] = tokens;
    }
    return { maskedItems, tokenMap };
}

function isSuspiciousHallucination(orig, candidate) {
    const o = String(orig || "").trim();
    const c = String(candidate || "").trim();
    if (!c) return true;
    const maxLen = o.length <= 40 ? Math.max(80, o.length * 4) : (o.length * 3 + 40);
    if (c.length > maxLen) return true;
    if (/(قال تعالى|صلى الله عليه|رضي الله|عن أبي هريرة|رواه البخاري|رواه مسلم|\[\s*[^\]]+:\s*\d+\s*\])/.test(c)) {
        return true;
    }
    return false;
}

function restoreBatch(entries, rawObj, tokenMap) {
    if (!rawObj || typeof rawObj !== "object" || Array.isArray(rawObj)) return null;
    const out = {};
    let count = 0;
    for (const [k, orig] of entries) {
        if (typeof rawObj[k] === "string" && rawObj[k].trim()) {
            const restored = restoreTokens(rawObj[k], tokenMap[k] || []);
            if (isSuspiciousHallucination(orig, restored)) {
                out[k] = orig;
            } else {
                out[k] = restored;
                count++;
            }
        } else {
            out[k] = orig;
        }
    }
    return count > 0 ? out : null;
}

const MODEL_DISCOVERY_TTL_MS = 6 * 60 * 60 * 1000;
let discoveredGemini = { ts: 0, models: [] };
let discoveredGroq = { ts: 0, models: [] };

function isRetryableModelError(status, errBody) {
    return status === 404 || status === 429 || (status === 400 && /decommission|deprecated|not.?found|invalid.?model/i.test(errBody));
}

async function discoverGeminiModels(apiKey) {
    const now = Date.now();
    if (discoveredGemini.models.length > 0 && now - discoveredGemini.ts < MODEL_DISCOVERY_TTL_MS) {
        return discoveredGemini.models;
    }
    try {
        const res = await fetch(`https://generativelanguage.googleapis.com/v1beta/models?key=${encodeURIComponent(apiKey.trim())}`, {
            signal: AbortSignal.timeout(6000)
        });
        if (!res.ok) return [];
        const data = await res.json();
        const list = (data?.models || [])
            .filter(m => Array.isArray(m.supportedGenerationMethods) && m.supportedGenerationMethods.includes("generateContent"))
            .map(m => String(m.name || "").replace(/^models\//, ""))
            .filter(name => /flash/i.test(name) && !/image|tts|audio|live|thinking/i.test(name))
            .slice(0, 4);
        if (list.length > 0) discoveredGemini = { ts: now, models: list };
        return list;
    } catch (_) {
        return [];
    }
}

async function discoverGroqModels(apiKey) {
    const now = Date.now();
    if (discoveredGroq.models.length > 0 && now - discoveredGroq.ts < MODEL_DISCOVERY_TTL_MS) {
        return discoveredGroq.models;
    }
    try {
        const res = await fetch("https://api.groq.com/openai/v1/models", {
            headers: { "Authorization": `Bearer ${apiKey.trim()}` },
            signal: AbortSignal.timeout(6000)
        });
        if (!res.ok) return [];
        const data = await res.json();
        const score = (id) => {
            if (/gpt-oss-20b/i.test(id)) return 100;
            if (/llama-3\.3-70b/i.test(id)) return 90;
            if (/llama-3\.1-8b/i.test(id)) return 80;
            if (/qwen/i.test(id)) return 70;
            if (/llama/i.test(id)) return 60;
            return 10;
        };
        const list = (data?.data || [])
            .filter(m => m && m.id && m.active !== false && !/(whisper|tts|guard|safeguard|playai|orpheus|embed|vision)/i.test(m.id))
            .map(m => m.id)
            .sort((a, b) => score(b) - score(a))
            .slice(0, 5);
        if (list.length > 0) discoveredGroq = { ts: now, models: list };
        return list;
    } catch (_) {
        return [];
    }
}

async function translateBatchViaGemini(apiKey, entries, sourceLang, targetLang, preferredModel = "") {
    const { maskedItems, tokenMap } = prepareBatch(entries);
    const tryModels = async (models, errs) => {
        for (const model of models) {
            const url = `https://generativelanguage.googleapis.com/v1beta/models/${model}:generateContent?key=${encodeURIComponent(apiKey.trim())}`;
            const res = await fetch(url, {
                method: "POST",
                headers: { "Content-Type": "application/json" },
                signal: AbortSignal.timeout(12000),
                body: JSON.stringify({
                    systemInstruction: { parts: [{ text: buildLlmSystemPrompt(sourceLang, targetLang) }] },
                    contents: [{ role: "user", parts: [{ text: JSON.stringify(maskedItems) }] }],
                    generationConfig: {
                        temperature: 0.1,
                        responseMimeType: "application/json",
                        ...(model.startsWith("gemini-2.5") ? { thinkingConfig: { thinkingBudget: 0 } } : {})
                    }
                })
            });
            if (!res.ok) {
                const errBody = await res.text().catch(() => "");
                errs.push(`${model}:${res.status}:${errBody.slice(0, 80)}`);
                if (isRetryableModelError(res.status, errBody)) continue;
                throw new Error(errs.join(" | "));
            }
            const data = await res.json();
            const rawText = data?.candidates?.[0]?.content?.parts?.[0]?.text || "";
            const parsed = JSON.parse(rawText.replace(/^```(?:json)?\s*|\s*```$/g, "").trim());
            const restored = restoreBatch(entries, parsed, tokenMap);
            if (restored) return restored;
            errs.push(`${model}:empty`);
        }
        return null;
    };

    const errs = [];
    const initial = [...new Set([preferredModel, "gemini-flash-latest"].filter(Boolean))];
    const firstHit = await tryModels(initial, errs);
    if (firstHit) return firstHit;

    const live = (await discoverGeminiModels(apiKey)).filter(m => !initial.includes(m));
    const secondHit = live.length > 0 ? await tryModels(live, errs) : null;
    if (secondHit) return secondHit;

    throw new Error(errs.join(" | ") || "Gemini failed");
}

async function translateBatchViaGroq(apiKey, entries, sourceLang, targetLang, preferredModel = "") {
    const { maskedItems, tokenMap } = prepareBatch(entries);
    const tryModels = async (models, errs) => {
        for (const model of models) {
            const res = await fetch("https://api.groq.com/openai/v1/chat/completions", {
                method: "POST",
                headers: {
                    "Content-Type": "application/json",
                    "Authorization": `Bearer ${apiKey.trim()}`
                },
                signal: AbortSignal.timeout(12000),
                body: JSON.stringify({
                    model,
                    temperature: 0.1,
                    response_format: { type: "json_object" },
                    messages: [
                        { role: "system", content: buildLlmSystemPrompt(sourceLang, targetLang) },
                        { role: "user", content: JSON.stringify(maskedItems) }
                    ]
                })
            });
            if (!res.ok) {
                const errBody = await res.text().catch(() => "");
                errs.push(`${model}:${res.status}:${errBody.slice(0, 80)}`);
                if (isRetryableModelError(res.status, errBody)) continue;
                throw new Error(errs.join(" | "));
            }
            const data = await res.json();
            const rawText = data?.choices?.[0]?.message?.content || "";
            const parsed = JSON.parse(rawText.replace(/^```(?:json)?\s*|\s*```$/g, "").trim());
            const restored = restoreBatch(entries, parsed, tokenMap);
            if (restored) return restored;
            errs.push(`${model}:empty`);
        }
        return null;
    };

    const errs = [];
    const live = await discoverGroqModels(apiKey);
    const models = [...new Set([preferredModel, ...live, "openai/gpt-oss-20b"].filter(Boolean))];
    const hit = await tryModels(models, errs);
    if (hit) return hit;

    throw new Error(errs.join(" | ") || "Groq failed");
}

async function translateSingleWorkersAi(ai, text, sourceLang, targetLang) {
    const str = String(text ?? "");
    if (!str.trim()) return str;
    const { masked, tokens } = protectTokens(str);
    if (!/[A-Za-z\u0080-\uFFFF]/.test(masked.replace(/__T\d+__/g, ""))) {
        return str;
    }
    try {
        const res = await ai.run("@cf/meta/m2m100-1.2b", {
            text: masked,
            source_lang: sourceLang,
            target_lang: targetLang
        });
        const raw = (res && typeof res.translated_text === "string") ? res.translated_text : masked;
        const restored = restoreTokens(raw, tokens);
        return isSuspiciousHallucination(str, restored) ? str : restored;
    } catch (_) {
        return str;
    }
}

async function translateBatchWorkersAi(ai, entries, sourceLang, targetLang, concurrency = 16) {
    const out = {};
    for (let i = 0; i < entries.length; i += concurrency) {
        const slice = entries.slice(i, i + concurrency);
        const results = await Promise.all(
            slice.map(async ([k, v]) => [k, await translateSingleWorkersAi(ai, v, sourceLang, targetLang)])
        );
        for (const [k, tv] of results) out[k] = tv;
    }
    if (out["drawer.waggleExchange"]) {
        const tr = out["drawer.waggleExchange"].trim();
        if (tr.toLowerCase() === "waggle exchange" || /^waggle\b/i.test(tr)) {
            out["drawer.waggleExchange"] = await translateSingleWorkersAi(ai, "Data Exchange", sourceLang, targetLang);
        }
    }
    return out;
}

async function translateWithFallback(env, entries, sourceLang, targetLang) {
    const chunkSize = 80;
    const errors = [];
    const runChunkedLlm = async (fn) => {
        const chunks = [];
        for (let i = 0; i < entries.length; i += chunkSize) {
            chunks.push(entries.slice(i, i + chunkSize));
        }
        const results = await Promise.all(chunks.map(fn));
        const merged = {};
        for (const part of results) {
            if (!part) return null;
            Object.assign(merged, part);
        }
        return merged;
    };

    if (env.GROQ_API_KEY) {
        try {
            const out = await runChunkedLlm((c) => translateBatchViaGroq(env.GROQ_API_KEY, c, sourceLang, targetLang, (env.GROQ_MODEL || "").trim()));
            if (out && Object.keys(out).length > 0) return { provider: "groq", translations: out, errors };
            errors.push("groq: empty output");
        } catch (e) {
            errors.push(`groq: ${e?.message || e}`);
            console.warn("Groq translation failed, trying fallback:", e?.message || e);
        }
    }

    if (env.GEMINI_API_KEY) {
        try {
            const out = await runChunkedLlm((c) => translateBatchViaGemini(env.GEMINI_API_KEY, c, sourceLang, targetLang, (env.GEMINI_MODEL || "").trim()));
            if (out && Object.keys(out).length > 0) return { provider: "gemini", translations: out, errors };
            errors.push("gemini: empty output");
        } catch (e) {
            errors.push(`gemini: ${e?.message || e}`);
            console.warn("Gemini translation failed, trying fallback:", e?.message || e);
        }
    }

    if (env.AI) {
        const aiSrc = sourceLang === "auto" ? "en" : sourceLang;
        const out = await translateBatchWorkersAi(env.AI, entries, aiSrc, targetLang);
        return { provider: "workers-ai", translations: out, errors };
    }

    return null;
}

export default {
    async fetch(request, env, ctx) {
        const origin = request.headers.get("Origin") || "";
        const headers = {
            ...corsHeaders(origin),
            "Content-Type": "application/json; charset=utf-8"
        };

        if (request.method === "OPTIONS") {
            return new Response(null, { status: 204, headers });
        }

        if (request.method !== "POST") {
            return new Response(JSON.stringify({ ok: false, error: "Method not allowed" }), { status: 405, headers });
        }

        if (origin && !isAllowedOrigin(origin)) {
            return new Response(JSON.stringify({ ok: false, error: "Origin not allowed" }), { status: 403, headers });
        }

        if (!env || (!env.GEMINI_API_KEY && !env.GROQ_API_KEY && !env.AI)) {
            return new Response(JSON.stringify({ ok: false, error: "No translation backend configured." }), { status: 500, headers });
        }

        let body;
        try {
            body = await request.json();
        } catch (_) {
            return new Response(JSON.stringify({ ok: false, error: "Invalid JSON body" }), { status: 400, headers });
        }

        const sourceLang = String(body.sourceLang || "en").split("-")[0].toLowerCase().trim() || "en";
        const targetLang = String(body.targetLang || "").split("-")[0].toLowerCase().trim();
        const masterHash = typeof body.masterHash === "string" ? body.masterHash.replace(/[^a-zA-Z0-9_-]/g, "") : "";
        const items = (body.items && typeof body.items === "object" && !Array.isArray(body.items)) ? body.items : null;

        if (!targetLang || !/^[a-z]{2,3}$/.test(targetLang) || !items) {
            return new Response(JSON.stringify({ ok: false, error: "Invalid targetLang or items" }), { status: 400, headers });
        }

        const entries = Object.entries(items).slice(0, 400);
        if (entries.length === 0) {
            return new Response(JSON.stringify({ ok: true, translations: {} }), { status: 200, headers });
        }

        // Cache static UI catalog requests by (sourceLang, targetLang, masterHash)
        const cache = caches.default;
        const cacheKey = masterHash ? `v3:${sourceLang}:${targetLang}:${masterHash}` : null;
        if (cacheKey && memoryUiCache.has(cacheKey)) {
            return new Response(memoryUiCache.get(cacheKey), { status: 200, headers });
        }
        const cacheKeyUrl = masterHash
            ? `https://hywe-translate-cache.internal/ui/v3/${sourceLang}/${targetLang}/${masterHash}`
            : null;
        if (cacheKeyUrl) {
            const cached = await cache.match(new Request(cacheKeyUrl));
            if (cached) {
                const cachedText = await cached.text();
                if (cacheKey) memoryUiCache.set(cacheKey, cachedText);
                return new Response(cachedText, { status: 200, headers });
            }
        }
        if (cacheKey && env.TRANSLATE_CACHE) {
            const kvCached = await env.TRANSLATE_CACHE.get(cacheKey);
            if (kvCached) {
                memoryUiCache.set(cacheKey, kvCached);
                return new Response(kvCached, { status: 200, headers });
            }
        }

        if (isRateLimited(request, origin)) {
            return new Response(JSON.stringify({ ok: false, error: "Rate limit exceeded. Please wait a moment." }), { status: 429, headers });
        }

        const result = await translateWithFallback(env, entries, sourceLang, targetLang);
        if (!result || !result.translations) {
            return new Response(JSON.stringify({ ok: false, error: "Translation failed across all backends." }), { status: 502, headers });
        }

        const payload = JSON.stringify({
            ok: true,
            provider: result.provider,
            translations: result.translations,
            ...(result.errors.length > 0 ? { fallbackErrors: result.errors } : {})
        });

        let changedCount = 0;
        for (const [k, orig] of entries) {
            const tv = result.translations[k];
            if (typeof tv === "string" && tv.trim() && tv.trim() !== String(orig).trim()) {
                changedCount++;
            }
        }
        const shouldCache = Boolean(cacheKey && result.provider !== "workers-ai" && changedCount >= Math.max(1, Math.floor(entries.length * 0.2)));

        if (shouldCache) {
            if (memoryUiCache.size >= 40) {
                const firstKey = memoryUiCache.keys().next().value;
                memoryUiCache.delete(firstKey);
            }
            memoryUiCache.set(cacheKey, payload);
        }
        if (shouldCache && env.TRANSLATE_CACHE) {
            ctx.waitUntil(env.TRANSLATE_CACHE.put(cacheKey, payload, { expirationTtl: 2592000 }));
        }
        if (shouldCache && cacheKeyUrl) {
            const toCache = new Response(payload, {
                status: 200,
                headers: {
                    "Content-Type": "application/json; charset=utf-8",
                    "Cache-Control": "public, max-age=2592000"
                }
            });
            ctx.waitUntil(cache.put(new Request(cacheKeyUrl), toCache));
        }

        return new Response(payload, { status: 200, headers });
    }
};

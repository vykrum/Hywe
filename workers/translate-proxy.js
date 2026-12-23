/**
 * Cloudflare Worker: HYWE Multilingual Translation Proxy
 *
 * Translation chain (automatic fallback):
 *   1. Gemini API (env.GEMINI_API_KEY) — highest accuracy for architectural & Indic scripts
 *   2. Groq API (env.GROQ_API_KEY)     — fast LLM fallback
 *   3. Workers AI (env.AI)             — zero-key built-in fallback (@cf/meta/m2m100-1.2b)
 *
 * Static UI catalog requests (with masterHash) are edge-cached for 30 days via caches.default.
 */

const ALLOWED_ORIGINS = new Set([
    "https://hywe.in",
    "https://www.hywe.in",
    "https://vykrum.github.io"
]);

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
        `3. Use concise, natural architectural/CAD terminology in "${targetLang}" (e.g., Boundary = site boundary, Nest = nested sub-level, Elevate = raise level, Flow = spatial circulation).` +
        (targetLang !== "en"
            ? `\n4. For key "drawer.waggleExchange", if "Waggle Exchange" does not translate naturally, translate "Data Exchange" instead.\n5. Never leave English/Latin words untranslated in non-Latin scripts (except __T...__ tokens).`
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

function restoreBatch(entries, rawObj, tokenMap) {
    if (!rawObj || typeof rawObj !== "object" || Array.isArray(rawObj)) return null;
    const out = {};
    let count = 0;
    for (const [k, orig] of entries) {
        if (typeof rawObj[k] === "string" && rawObj[k].trim()) {
            out[k] = restoreTokens(rawObj[k], tokenMap[k] || []);
            count++;
        } else {
            out[k] = orig;
        }
    }
    return count > 0 ? out : null;
}

async function translateBatchViaGemini(apiKey, entries, sourceLang, targetLang) {
    const { maskedItems, tokenMap } = prepareBatch(entries);
    const models = ["gemini-2.5-flash", "gemini-2.0-flash", "gemini-1.5-flash"];
    let lastErr = "";
    for (const model of models) {
        const url = `https://generativelanguage.googleapis.com/v1beta/models/${model}:generateContent?key=${encodeURIComponent(apiKey)}`;
        const res = await fetch(url, {
            method: "POST",
            headers: { "Content-Type": "application/json" },
            body: JSON.stringify({
                systemInstruction: { parts: [{ text: buildLlmSystemPrompt(sourceLang, targetLang) }] },
                contents: [{ role: "user", parts: [{ text: JSON.stringify(maskedItems) }] }],
                generationConfig: {
                    temperature: 0.1,
                    responseMimeType: "application/json"
                }
            })
        });
        if (!res.ok) {
            const errBody = await res.text().catch(() => "");
            lastErr = `Gemini ${model} HTTP ${res.status}: ${errBody.slice(0, 140)}`;
            if (res.status === 404) continue;
            throw new Error(lastErr);
        }
        const data = await res.json();
        const rawText = data?.candidates?.[0]?.content?.parts?.[0]?.text || "";
        const parsed = JSON.parse(rawText.replace(/^```(?:json)?\s*|\s*```$/g, "").trim());
        return restoreBatch(entries, parsed, tokenMap);
    }
    throw new Error(lastErr || "Gemini models returned 404");
}

async function translateBatchViaGroq(apiKey, entries, sourceLang, targetLang) {
    const { maskedItems, tokenMap } = prepareBatch(entries);
    const models = ["llama-3.3-70b-versatile", "llama-3.1-8b-instant", "meta-llama/llama-4-scout-17b-16e-instruct"];
    let lastErr = "";
    for (const model of models) {
        const res = await fetch("https://api.groq.com/openai/v1/chat/completions", {
            method: "POST",
            headers: {
                "Content-Type": "application/json",
                "Authorization": `Bearer ${apiKey}`
            },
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
            lastErr = `Groq ${model} HTTP ${res.status}: ${errBody.slice(0, 140)}`;
            if (res.status === 404) continue;
            throw new Error(lastErr);
        }
        const data = await res.json();
        const rawText = data?.choices?.[0]?.message?.content || "";
        const parsed = JSON.parse(rawText.replace(/^```(?:json)?\s*|\s*```$/g, "").trim());
        return restoreBatch(entries, parsed, tokenMap);
    }
    throw new Error(lastErr || "Groq models returned 404");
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
        return restoreTokens(raw, tokens);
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

    if (env.GEMINI_API_KEY) {
        try {
            const out = await runChunkedLlm((c) => translateBatchViaGemini(env.GEMINI_API_KEY, c, sourceLang, targetLang));
            if (out && Object.keys(out).length > 0) return { provider: "gemini", translations: out, errors };
            errors.push("gemini: empty output");
        } catch (e) {
            errors.push(`gemini: ${e?.message || e}`);
            console.warn("Gemini translation failed, trying fallback:", e?.message || e);
        }
    }

    if (env.GROQ_API_KEY) {
        try {
            const out = await runChunkedLlm((c) => translateBatchViaGroq(env.GROQ_API_KEY, c, sourceLang, targetLang));
            if (out && Object.keys(out).length > 0) return { provider: "groq", translations: out, errors };
            errors.push("groq: empty output");
        } catch (e) {
            errors.push(`groq: ${e?.message || e}`);
            console.warn("Groq translation failed, trying fallback:", e?.message || e);
        }
    }

    if (env.AI) {
        const out = await translateBatchWorkersAi(env.AI, entries, sourceLang, targetLang);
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

        if (request.method === "GET") {
            const diag = { gemini: [], groq: [] };
            if (env.GEMINI_API_KEY) {
                try {
                    const r = await fetch(`https://generativelanguage.googleapis.com/v1beta/models?key=${encodeURIComponent(env.GEMINI_API_KEY)}`);
                    const d = await r.json();
                    diag.gemini = r.ok ? (d.models || []).map(m => m.name).slice(0, 20) : [`HTTP ${r.status}`];
                } catch (e) { diag.gemini = [String(e)]; }
            }
            if (env.GROQ_API_KEY) {
                try {
                    const r = await fetch("https://api.groq.com/openai/v1/models", {
                        headers: { "Authorization": `Bearer ${env.GROQ_API_KEY}` }
                    });
                    const d = await r.json();
                    diag.groq = r.ok ? (d.data || []).map(m => m.id).slice(0, 20) : [`HTTP ${r.status}`];
                } catch (e) { diag.groq = [String(e)]; }
            }
            return new Response(JSON.stringify(diag), { status: 200, headers });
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

        // Edge-cache static UI catalog requests globally by (sourceLang, targetLang, masterHash)
        const cache = caches.default;
        const cacheKeyUrl = masterHash
            ? `https://hywe-translate-cache.internal/ui/${sourceLang}/${targetLang}/${masterHash}`
            : null;
        if (cacheKeyUrl) {
            const cached = await cache.match(new Request(cacheKeyUrl));
            if (cached) {
                const cachedText = await cached.text();
                return new Response(cachedText, { status: 200, headers });
            }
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

        if (cacheKeyUrl) {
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

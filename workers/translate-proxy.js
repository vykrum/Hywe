/**
 * Cloudflare Worker: HYWE Multilingual Translation Proxy
 *
 * Uses Cloudflare Workers AI (@cf/meta/m2m100-1.2b) with Edge Cache (caches.default)
 * so the static UI catalog is translated once per language globally and served in ~50ms.
 *
 * Bindings required in Cloudflare:
 *   - AI (Workers AI binding, configured in wrangler.toml or Dashboard -> Settings -> Bindings)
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

async function translateSingle(ai, text, sourceLang, targetLang) {
    const str = String(text ?? "");
    if (!str.trim()) return str;
    const { masked, tokens } = protectTokens(str);
    // If the string is only protected tokens, skip model call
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

async function translateBatch(ai, entries, sourceLang, targetLang, concurrency = 16) {
    const out = {};
    for (let i = 0; i < entries.length; i += concurrency) {
        const slice = entries.slice(i, i + concurrency);
        const results = await Promise.all(
            slice.map(async ([k, v]) => [k, await translateSingle(ai, v, sourceLang, targetLang)])
        );
        for (const [k, tv] of results) {
            out[k] = tv;
        }
    }
    if (out["drawer.waggleExchange"]) {
        const tr = out["drawer.waggleExchange"].trim();
        if (tr.toLowerCase() === "waggle exchange" || /^waggle\b/i.test(tr)) {
            out["drawer.waggleExchange"] = await translateSingle(ai, "Data Exchange", sourceLang, targetLang);
        }
    }
    return out;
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

        if (!env || !env.AI) {
            return new Response(JSON.stringify({ ok: false, error: "Workers AI binding (AI) is not configured." }), { status: 500, headers });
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

        const translations = await translateBatch(env.AI, entries, sourceLang, targetLang);
        const payload = JSON.stringify({ ok: true, translations });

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

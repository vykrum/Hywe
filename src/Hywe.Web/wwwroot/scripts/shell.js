// @ts-nocheck
// ============================================================================
// Hywe Shell & Global Interop Utilities
// Unified browser runtime bridge for PWA lifecycle, DOM interaction,
// SVG serialization, URL hash state, and service integrations.
// ============================================================================

// --- Service Worker Registration ---
if ('serviceWorker' in navigator) {
    window.addEventListener('load', () => {
        navigator.serviceWorker.register('/service-worker.js')
            .then(reg => console.log('Service worker registered:', reg))
            .catch(err => console.error('Service worker registration failed:', err));
    });
}

// --- URL Hash State Management ---
window.getUrlHash = function () {
    let hash = "";
    if (window.location.hash && window.location.hash.length > 1) {
        hash = window.location.hash.substring(1);
    } else {
        const url = window.location.href;
        const idx = url.indexOf('#');
        if (idx !== -1) hash = url.substring(idx + 1);
    }
    return hash ? decodeURIComponent(hash).replace(/\s+/g, '') : "";
};

window.setUrlHash = function (hash) {
    if (hash) {
        const clean = hash.replace(/\s+/g, '');
        window.history.replaceState(null, null, "#" + clean);
    } else {
        window.history.replaceState(null, null, window.location.pathname);
    }
};

window.shareUrl = async (title, text, url) => {
    if (navigator.share) {
        try {
            await navigator.share({ title, text, url });
            return true;
        } catch (e) {
            if (e.name !== 'AbortError') console.error(e);
            return window.copyToClipboard(url);
        }
    }
    return window.copyToClipboard(url);
};

window.shareCompressedHash = async (title, text, hash) => {
    const clean = hash ? hash.replace(/\s+/g, '') : "";
    const fullUrl = window.location.origin + window.location.pathname + (clean ? "#" + clean : "");
    return window.shareUrl(title, text, fullUrl);
};

// --- DOM Interaction & Pointer Management ---
window.capturePointer = function (elemId, ptrId) {
    try {
        var el = document.getElementById(elemId);
        if (el && el.setPointerCapture) el.setPointerCapture(ptrId);
    } catch (e) {}
};

window.releasePointer = function (elemId, ptrId) {
    try {
        var el = document.getElementById(elemId);
        if (el && el.releasePointerCapture) el.releasePointerCapture(ptrId);
    } catch (e) {}
};

window.clickElement = (id) => {
    const el = document.getElementById(id);
    if (el) el.click();
};

window.getElementValue = (id) => {
    const el = document.getElementById(id);
    return el ? el.value : "";
};

window.copyToClipboard = async function (text) {
    if (navigator.clipboard && navigator.clipboard.writeText) {
        try {
            await navigator.clipboard.writeText(text);
            return true;
        } catch (_) {
            return false;
        }
    }
    return false;
};

// --- SVG Layout & Coordinates Utilities ---
window.getSvgInfo = function (svgId) {
    const svg = document.getElementById(svgId);
    if (!svg) {
        return {
            left: 0, top: 0, width: window.innerWidth, height: window.innerHeight,
            viewBoxX: 0, viewBoxY: 0, viewBoxW: window.innerWidth,
            viewBoxH: window.innerHeight
        };
    }
    const rect = svg.getBoundingClientRect();
    let vb = { x: 0, y: 0, w: rect.width, h: rect.height };
    try {
        const vbStr = svg.getAttribute('viewBox');
        if (vbStr) {
            const parts = vbStr.trim().split(/\s+|,/).map(parseFloat);
            if (parts.length >= 4 && parts.every(p => !isNaN(p))) {
                vb.x = parts[0]; vb.y = parts[1]; vb.w = parts[2]; vb.h = parts[3];
            } else {
                vb.w = rect.width; vb.h = rect.height;
            }
        } else if (svg.viewBox && svg.viewBox.baseVal) {
            vb = {
                x: svg.viewBox.baseVal.x,
                y: svg.viewBox.baseVal.y,
                w: svg.viewBox.baseVal.width || rect.width,
                h: svg.viewBox.baseVal.height || rect.height
            };
        }
    } catch (e) {
        vb = { x: 0, y: 0, w: rect.width, h: rect.height };
    }

    return {
        left: rect.left,
        top: rect.top,
        width: rect.width,
        height: rect.height,
        viewBoxX: vb.x,
        viewBoxY: vb.y,
        viewBoxW: vb.w,
        viewBoxH: vb.h
    };
};

window.getSvgWidth = function (svgId) {
    const el = document.getElementById(svgId);
    if (el) {
        const r = el.getBoundingClientRect();
        if (r && r.width > 0) return r.width;
    }
    const container = document.getElementById('hywe-svg-wrapper') || document.getElementById('map-and-svg-container') || document.querySelector('.boundary-svg-container');
    if (container) {
        const r = container.getBoundingClientRect();
        if (r && r.width > 0) return r.width;
    }
    return Math.min(800, Math.max(280, (window.innerWidth || 360) - 32));
};

window.getSvgCoords = function (svgId, clientX, clientY) {
    const svg = document.getElementById(svgId);
    if (!svg || !svg.createSVGPoint) return { x: clientX, y: clientY };

    const pt = svg.createSVGPoint();
    pt.x = clientX;
    pt.y = clientY;

    const ctm = svg.getScreenCTM();
    if (!ctm) {
        const info = window.getSvgInfo(svgId);
        return {
            x: info.viewBoxX + (clientX - info.left) * info.viewBoxW / info.width,
            y: info.viewBoxY + (clientY - info.top) * info.viewBoxH / info.height
        };
    }

    const inv = ctm.inverse();
    const svgP = pt.matrixTransform(inv);
    return { x: svgP.x, y: svgP.y };
};

// --- File Downloads & Serialization ---
window.triggerDirectDownload = function (blobOrUrl, fileName) {
    console.log("[Hywe Debug] triggerDirectDownload: initiating download for " + fileName);
    let url = blobOrUrl;
    let needsRevoke = false;
    if (blobOrUrl instanceof Blob) {
        url = URL.createObjectURL(blobOrUrl);
        needsRevoke = true;
    }
    const a = document.createElement("a");
    a.style.display = "none";
    a.href = url;
    a.download = fileName;
    document.body.appendChild(a);
    a.click();
    setTimeout(() => {
        if (a.parentNode) {
            document.body.removeChild(a);
        }
        if (needsRevoke) {
            URL.revokeObjectURL(url);
        }
    }, 60000);
};

window.downloadFile = async function (fileName, content, contentType) {
    const blob = (content instanceof Blob)
        ? content
        : new Blob([content], { type: contentType || "application/octet-stream" });

    // On mobile, the Web Share API provides a superior native sharing experience
    const isMobile = /Android|webOS|iPhone|iPad|iPod|BlackBerry|IEMobile|Opera Mini/i.test(navigator.userAgent);
    if (isMobile && navigator.canShare) {
        try {
            const file = new File([blob], fileName, { type: contentType || blob.type });
            if (navigator.canShare({ files: [file] })) {
                await navigator.share({
                    files: [file],
                    title: fileName,
                    text: "Hywe Export"
                });
                return;
            }
        } catch (e) {
            console.warn("Web Share API cancelled or not supported, falling back to direct download", e);
        }
    }

    // Direct, synchronous Blob download via Object URL
    window.triggerDirectDownload(blob, fileName);
};

// --- Architectural Titleblock & Template Engine (Delegated to F# Titleblock.apply) ---
window.applyArchitecturalTitleblock = function (svgString, meta) {
    if (!svgString || typeof svgString !== "string") return svgString;
    if (svgString.includes('id="hywe-titleblock-container"')) return svgString;
    const metaStr = typeof meta === "string" ? meta : JSON.stringify(meta || {});
    try {
        if (typeof DotNet !== "undefined" && DotNet.invokeMethod) {
            return DotNet.invokeMethod('Hywe.Web', 'ApplyArchitecturalTitleblock', svgString, metaStr);
        }
    } catch (e) {
        console.warn("[Hywe Titleblock] JS bridge error:", e);
    }
    return svgString;
};

window.downloadSvgWithTitleblock = function (filename, svgString, metadata) {
    if (typeof metadata === "string") {
        try { metadata = JSON.parse(metadata); } catch (e) { metadata = {}; }
    }
    console.log("[Hywe Debug] downloadSvgWithTitleblock called:", { filename, metadata });
    const withTitleblock = window.applyArchitecturalTitleblock(svgString, metadata);
    const xmlHeader = '<?xml version="1.0" standalone="no"?>\r\n';
    window.downloadFile(filename, xmlHeader + withTitleblock, "image/svg+xml;charset=utf-8");
};

window.downloadSvgFile = function (svgId, filename, metadata) {
    if (typeof metadata === "string") {
        try { metadata = JSON.parse(metadata); } catch (e) { metadata = {}; }
    }
    console.log("[Hywe Debug] downloadSvgFile called:", { svgId, filename, metadata });
    const svg = document.getElementById(svgId);
    if (!svg) {
        console.warn("[Hywe Debug] downloadSvgFile: element not found:", svgId);
        return;
    }

    const serializer = new XMLSerializer();
    let source = serializer.serializeToString(svg);
    source = source.replace(/<!--.*?-->/g, "");
    source = source.replace(/xmlns="http:\/\/www\.w3\.org\/1999\/xhtml"/g, "");

    if (!source.includes('xmlns="http://www.w3.org/2000/svg"')) {
        source = source.replace('<svg ', '<svg xmlns="http://www.w3.org/2000/svg" ');
    }
    if (!source.includes('xmlns:xlink=')) {
        source = source.replace('<svg ', '<svg xmlns:xlink="http://www.w3.org/1999/xlink" ');
    }

    source = source.replace(/<textpath/g, "<textPath")
                   .replace(/<\/textpath>/g, "</textPath>")
                   .replace(/viewbox=/g, "viewBox=")
                   .replace(/startoffset=/g, "startOffset=")
                   .replace(/textlength=/g, "textLength=")
                   .replace(/lengthadjust=/g, "lengthAdjust=");

    // Strip colon-prefixed attributes not declared in XML namespaces (e.g. Blazor event stops)
    source = source.replace(/\s+([a-zA-Z0-9_-]+:[a-zA-Z0-9_-]+)(?:=["'][^"']*["'])?/gi, function(match, p1) {
        const lower = p1.toLowerCase();
        return (lower.startsWith("xmlns:") || lower.startsWith("xlink:") || lower.startsWith("xml:")) ? match : "";
    });

    const withTitleblock = window.applyArchitecturalTitleblock(source, metadata);
    const xmlHeader = '<?xml version="1.0" standalone="no"?>\r\n';
    const finalSvg = xmlHeader + withTitleblock;
    window.downloadFile(filename, finalSvg, "image/svg+xml;charset=utf-8");
};

window.downloadSvgAsPng = function (fileName, svgString, metadata) {
    if (typeof metadata === "string") {
        try { metadata = JSON.parse(metadata); } catch (e) { metadata = {}; }
    }
    const withTitleblock = window.applyArchitecturalTitleblock(svgString, metadata);

    // Parse viewBox or width/height attributes
    let vbMinX = 0, vbMinY = 0, vbW = 800, vbH = 600;
    const vbMatch = withTitleblock.match(/viewBox=["']\s*([-\d.]+)\s+([-\d.]+)\s+([-\d.]+)\s+([-\d.]+)["']/i);
    if (vbMatch) {
        vbMinX = parseFloat(vbMatch[1]) || 0;
        vbMinY = parseFloat(vbMatch[2]) || 0;
        vbW = parseFloat(vbMatch[3]) || 800;
        vbH = parseFloat(vbMatch[4]) || 600;
    } else {
        const wMatch = withTitleblock.match(/width=["']\s*([-\d.]+)["']/i);
        const hMatch = withTitleblock.match(/height=["']\s*([-\d.]+)["']/i);
        if (wMatch) vbW = parseFloat(wMatch[1]) || 800;
        if (hMatch) vbH = parseFloat(hMatch[1]) || 600;
    }
    if (vbW <= 0) vbW = 800;
    if (vbH <= 0) vbH = 600;

    // High-resolution scaling: target ~3600px on the longest edge (print/presentation standard ~300 DPI)
    const maxDim = Math.max(vbW, vbH);
    const targetLongEdge = 3600;
    const scale = Math.max(3.0, Math.min(6.0, targetLongEdge / maxDim));
    const hiresW = Math.round(vbW * scale);
    const hiresH = Math.round(vbH * scale);

    // Inject high-res width and height into root <svg> so the browser vector engine
    // rasterizes directly at hiresW x hiresH rather than upscaling an 800x600 bitmap
    let hiresSvg = withTitleblock;
    let replaced = false;
    hiresSvg = hiresSvg.replace(/<svg\b([^>]*?)>/i, function (match, attrs) {
        replaced = true;
        let clean = attrs
            .replace(/\bwidth=["'][^"']*["']/gi, "")
            .replace(/\bheight=["'][^"']*["']/gi, "")
            .trim();
        if (!/viewBox\s*=/i.test(clean)) {
            clean += ' viewBox="' + vbMinX + ' ' + vbMinY + ' ' + vbW + ' ' + vbH + '"';
        }
        return '<svg ' + clean + ' width="' + hiresW + '" height="' + hiresH + '">';
    });

    if (!replaced) {
        hiresSvg = '<svg xmlns="http://www.w3.org/2000/svg" viewBox="' + vbMinX + ' ' + vbMinY + ' ' + vbW + ' ' + vbH + '" width="' + hiresW + '" height="' + hiresH + '">' + hiresSvg + '</svg>';
    }

    let objectUrl = null;
    let url;
    try {
        const svgBlob = new Blob([hiresSvg], { type: "image/svg+xml;charset=utf-8" });
        objectUrl = URL.createObjectURL(svgBlob);
        url = objectUrl;
    } catch (e) {
        url = "data:image/svg+xml;charset=utf-8," + encodeURIComponent(hiresSvg);
    }

    const img = new Image();
    img.crossOrigin = "anonymous";
    img.onload = function () {
        if (objectUrl) {
            try { URL.revokeObjectURL(objectUrl); } catch (_) {}
        }

        const canvas = document.createElement("canvas");
        canvas.width = hiresW;
        canvas.height = hiresH;
        const ctx = canvas.getContext("2d");
        if (ctx) {
            ctx.imageSmoothingEnabled = true;
            ctx.imageSmoothingQuality = "high";
            ctx.fillStyle = "#ffffff";
            ctx.fillRect(0, 0, hiresW, hiresH);
            ctx.drawImage(img, 0, 0, hiresW, hiresH);
        }

        canvas.toBlob(function (pngBlob) {
            if (pngBlob !== null) {
                window.downloadFile(fileName, pngBlob, "image/png");
            } else {
                console.warn("Hywe: Canvas toBlob failed, falling back to toDataURL blob.");
                try {
                    const dataUrl = canvas.toDataURL("image/png");
                    const byteString = atob(dataUrl.split(',')[1]);
                    const mimeString = dataUrl.split(',')[0].split(':')[1].split(';')[0];
                    const ab = new ArrayBuffer(byteString.length);
                    const ia = new Uint8Array(ab);
                    for (let i = 0; i < byteString.length; i++) {
                        ia[i] = byteString.charCodeAt(i);
                    }
                    const fallbackBlob = new Blob([ab], { type: mimeString });
                    window.downloadFile(fileName, fallbackBlob, "image/png");
                } catch (err) {
                    console.error("Hywe: Failed to export canvas image:", err);
                }
            }
        }, "image/png");
    };
    img.onerror = function (e) {
        if (objectUrl) {
            try { URL.revokeObjectURL(objectUrl); } catch (_) {}
        }
        console.error("Hywe: Failed to render SVG into Image for PNG conversion. Falling back to SVG download.", e);
        const xmlHeader = '<?xml version="1.0" standalone="no"?>\r\n';
        const fallbackSvgName = fileName.replace(/\.png$/i, ".svg");
        window.downloadFile(fallbackSvgName, xmlHeader + withTitleblock, "image/svg+xml;charset=utf-8");
    };
    img.src = url;
};
window.downloadSvgElementAsPng = function (svgId, filename, metadata) {
    if (typeof metadata === "string") {
        try { metadata = JSON.parse(metadata); } catch (e) { metadata = {}; }
    }
    const svg = document.getElementById(svgId);
    if (!svg) {
        console.warn("[Hywe] downloadSvgElementAsPng: element not found:", svgId);
        return;
    }

    const serializer = new XMLSerializer();
    let source = serializer.serializeToString(svg);
    source = source.replace(/<!--.*?-->/g, "");
    source = source.replace(/xmlns="http:\/\/www\.w3\.org\/1999\/xhtml"/g, "");

    if (!source.includes('xmlns="http://www.w3.org/2000/svg"')) {
        source = source.replace('<svg ', '<svg xmlns="http://www.w3.org/2000/svg" ');
    }
    if (!source.includes('xmlns:xlink=')) {
        source = source.replace('<svg ', '<svg xmlns:xlink="http://www.w3.org/1999/xlink" ');
    }

    source = source.replace(/<textpath/g, "<textPath")
                   .replace(/<\/textpath>/g, "</textPath>")
                   .replace(/viewbox=/g, "viewBox=")
                   .replace(/startoffset=/g, "startOffset=")
                   .replace(/textlength=/g, "textLength=")
                   .replace(/lengthadjust=/g, "lengthAdjust=");

    // Strip colon-prefixed attributes not declared in XML namespaces
    source = source.replace(/\s+([a-zA-Z0-9_-]+:[a-zA-Z0-9_-]+)(?:=["'][^"']*["'])?/gi, function(match, p1) {
        const lower = p1.toLowerCase();
        return (lower.startsWith("xmlns:") || lower.startsWith("xlink:") || lower.startsWith("xml:")) ? match : "";
    });

    window.downloadSvgAsPng(filename, source, metadata);
};

const HYWE_LOGO_PATH = "M 167 836 Q 167 850 179 857 L 279 915 Q 317 937 317 893 L 317 600 Q 317 575 342 575 L 500 575 Q 525 575 525 600 L 525 738 Q 525 788 575 788 L 748 788 Q 841 788 760 834 L 488 992 Q 450 1013 488 1035 L 588 1093 Q 600 1100 613 1093 L 1021 857 Q 1033 850 1033 836 L 1033 364 Q 1033 350 1021 343 L 921 285 Q 883 263 883 307 L 883 613 Q 883 638 858 638 L 700 638 Q 675 638 675 613 L 675 450 Q 675 425 650 425 L 430 425 Q 337 425 418 378 L 713 208 Q 750 187 713 165 L 613 104 Q 600 100 588 104 L 179 343 Q 167 350 167 364 L 167 836 Z";

window.render3DTitleblockToCanvasAndDownload = function (filename, img3D, meta) {
    if (typeof meta === "string") {
        try { meta = JSON.parse(meta); } catch (e) { meta = {}; }
    }
    meta = meta || {};
    const projectTitle = meta.projectTitle || meta.ProjectTitle || "Hywe Exploration";
    const author = meta.author || meta.Author || "Hywe Design Team";
    const date = meta.date || meta.Date || new Date().toISOString().slice(0, 10);
    const level = meta.level || meta.Level || "L0";

    const origW = img3D.width || 800;
    const origH = img3D.height || 600;
    const sheetH = Math.round(origH * 1.2);
    const barH = Math.max(16, Math.round(sheetH * 0.056));
    const s = barH / 42;
    const bMargin = Math.max(4, Math.round(sheetH * 0.016));
    const padX = Math.round(sheetH * 0.04);
    let sheetW = Math.round(origW + padX * 2);

    const logoW = Math.round(44 * s);
    const wordmarkW = Math.round(100 * s);
    const dateW = Math.round(105 * s);
    const levelW = Math.round(85 * s);
    const minTextW = Math.round(200 * s);
    const minBarW = logoW + wordmarkW + dateW + levelW + minTextW;
    const minSheetW = minBarW + bMargin * 2;
    if (sheetW < minSheetW) {
        sheetW = minSheetW;
    }

    const bW = sheetW - bMargin * 2;
    const bH = sheetH - bMargin * 2;
    const drawingAreaH = bH - barH;
    const shiftX = Math.round((sheetW - origW) / 2);
    const shiftY = bMargin + Math.round((drawingAreaH - origH) / 2);

    // High resolution multiplier: scale canvas to ~3000px on the longest dimension
    const maxDim = Math.max(sheetW, sheetH);
    const scale = Math.max(2.0, Math.min(4.0, 3000.0 / Math.max(1, maxDim)));

    const canvas = document.createElement("canvas");
    canvas.width = Math.round(sheetW * scale);
    canvas.height = Math.round(sheetH * scale);
    const ctx = canvas.getContext("2d");
    if (!ctx) return;

    ctx.save();
    ctx.scale(scale, scale);
    ctx.imageSmoothingEnabled = true;
    ctx.imageSmoothingQuality = "high";

    // 1. White Background
    ctx.fillStyle = "#ffffff";
    ctx.fillRect(0, 0, sheetW, sheetH);

    // 2. 3D Render
    ctx.drawImage(img3D, shiftX, shiftY, origW, origH);

    // 3. Sheet Border
    ctx.strokeStyle = "#0f172a";
    ctx.lineWidth = Math.max(1, 1.2 * s);
    ctx.strokeRect(bMargin, bMargin, bW, bH);

    // 4. Single-Row Bottom Titlebar
    const barX = bMargin;
    const barY = bMargin + bH - barH;
    const barW = bW;

    ctx.beginPath();
    ctx.moveTo(barX, barY);
    ctx.lineTo(barX + barW, barY);
    ctx.stroke();

    const logoSize = Math.round(22 * s);
    const logoX = barX + Math.round((logoW - logoSize) / 2);
    const logoY = barY + Math.round((barH - logoSize) / 2);

    // Draw Hywe Logo Path
    if (window.Path2D) {
        ctx.save();
        ctx.translate(logoX, logoY);
        const logoScale = logoSize / 1200;
        ctx.scale(logoScale, logoScale);
        ctx.fillStyle = "#0f172a";
        ctx.fill(new Path2D(HYWE_LOGO_PATH));
        ctx.restore();
    }

    // Dividers
    ctx.strokeStyle = "#e2e8f0";
    ctx.lineWidth = Math.max(1, 1.0 * s);

    const wordmarkX = barX + logoW;
    ctx.beginPath(); ctx.moveTo(wordmarkX, barY); ctx.lineTo(wordmarkX, barY + barH); ctx.stroke();

    const projX = wordmarkX + wordmarkW;
    ctx.beginPath(); ctx.moveTo(projX, barY); ctx.lineTo(projX, barY + barH); ctx.stroke();

    const dateX = barX + barW - dateW;
    const levelX = dateX - levelW;
    const authorX = projX + Math.round(Math.max(minTextW, levelX - projX) * 0.58);

    ctx.beginPath(); ctx.moveTo(authorX, barY); ctx.lineTo(authorX, barY + barH); ctx.stroke();
    ctx.beginPath(); ctx.moveTo(levelX, barY); ctx.lineTo(levelX, barY + barH); ctx.stroke();
    ctx.beginPath(); ctx.moveTo(dateX, barY); ctx.lineTo(dateX, barY + barH); ctx.stroke();

    // Typography
    const textPadX = Math.max(3, Math.round(12 * s));
    const fontFam = "'Outfit', -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, Helvetica, Arial, sans-serif";

    // Wordmark
    ctx.fillStyle = "#0f172a";
    ctx.font = 'bold ' + Math.round(11.5 * s) + 'px ' + fontFam;
    ctx.fillText("H Y W E", wordmarkX + textPadX, barY + Math.round(barH * 0.45));
    ctx.fillStyle = "#64748b";
    ctx.font = '500 ' + Math.round(7.5 * s) + 'px ' + fontFam;
    ctx.fillText("www.hywe.in", wordmarkX + textPadX, barY + Math.round(barH * 0.74));

    // Project
    ctx.fillStyle = "#64748b";
    ctx.font = 'bold ' + Math.round(6.5 * s) + 'px ' + fontFam;
    ctx.fillText("PROJECT", projX + textPadX, barY + Math.round(barH * 0.36));
    ctx.fillStyle = "#0f172a";
    ctx.font = '600 ' + Math.round(11 * s) + 'px ' + fontFam;
    ctx.fillText(projectTitle, projX + textPadX, barY + Math.round(barH * 0.72));

    // Author
    ctx.fillStyle = "#64748b";
    ctx.font = 'bold ' + Math.round(6.5 * s) + 'px ' + fontFam;
    ctx.fillText("AUTHOR", authorX + textPadX, barY + Math.round(barH * 0.36));
    ctx.fillStyle = "#0f172a";
    ctx.font = '500 ' + Math.round(11 * s) + 'px ' + fontFam;
    ctx.fillText(author, authorX + textPadX, barY + Math.round(barH * 0.72));

    // Level
    ctx.fillStyle = "#64748b";
    ctx.font = 'bold ' + Math.round(6.5 * s) + 'px ' + fontFam;
    ctx.fillText("LEVEL", levelX + textPadX, barY + Math.round(barH * 0.36));
    ctx.fillStyle = "#0f172a";
    ctx.font = '600 ' + Math.round(11 * s) + 'px ' + fontFam;
    ctx.fillText(level, levelX + textPadX, barY + Math.round(barH * 0.72));

    // Date
    ctx.fillStyle = "#64748b";
    ctx.font = 'bold ' + Math.round(6.5 * s) + 'px ' + fontFam;
    ctx.fillText("DATE", dateX + textPadX, barY + Math.round(barH * 0.36));
    ctx.fillStyle = "#0f172a";
    ctx.font = '500 ' + Math.round(10.5 * s) + 'px ' + fontFam;
    ctx.fillText(date, dateX + textPadX, barY + Math.round(barH * 0.72));

    ctx.restore();

    // Export to PNG blob
    canvas.toBlob((blob) => {
        if (blob) {
            window.downloadFile(filename, blob, "image/png");
        } else {
            window.downloadFile(filename, img3D.src, "image/png");
        }
    }, "image/png");
};
window.download3DView = async function (canvasId, filename, format, metadata) {
    console.log("[Hywe Debug] download3DView called:", { canvasId, filename, format, metadata });
    if (typeof metadata === "string") {
        try { metadata = JSON.parse(metadata); } catch (e) { metadata = {}; }
    }
    const pngDataUrl = await window.captureCanvasWebGPU(canvasId);
    if (!pngDataUrl) {
        console.error("Hywe: captureCanvasWebGPU returned empty data URL.");
        return;
    }
    const img = new Image();
    await new Promise((resolve) => {
        img.onload = resolve;
        img.onerror = resolve;
        img.src = pngDataUrl;
    });
    const w = img.width || 800;
    const h = img.height || 600;
    const rawSvg = `<svg xmlns="http://www.w3.org/2000/svg" xmlns:xlink="http://www.w3.org/1999/xlink" viewBox="0 0 ${w} ${h}" width="${w}" height="${h}">
        <image href="${pngDataUrl}" xlink:href="${pngDataUrl}" width="${w}" height="${h}" preserveAspectRatio="xMidYMid meet" />
    </svg>`;
    const withTitleblock = window.applyArchitecturalTitleblock(rawSvg, metadata || {});
    if (format === 'svg') {
        const xmlHeader = '<?xml version="1.0" standalone="no"?>\r\n';
        window.downloadFile(filename, xmlHeader + withTitleblock, "image/svg+xml;charset=utf-8");
    } else {
        window.render3DTitleblockToCanvasAndDownload(filename, img, metadata);
    }
};

window.readHywFile = (fileInputId) => {
    const input = document.getElementById(fileInputId);
    if (!input || !input.files.length) return Promise.resolve("");

    return new Promise((resolve) => {
        const reader = new FileReader();
        reader.onload = (e) => {
            const result = e.target.result;
            input.value = "";
            resolve(result);
        };
        reader.readAsText(input.files[0]);
    });
};

window.openReport = function (html) {
    window._pendingReportHtml = html;
    const existing = document.getElementById('hywe-report-popup-banner');
    if (existing) existing.remove();

    const writeAndPrint = (win) => {
        win.document.open();
        win.document.write(html);
        win.document.close();
        win.focus();
        setTimeout(() => win.print(), 600);
    };

    let w = null;
    try {
        w = window.open('', '_blank');
    } catch (_) {
        w = null;
    }

    if (w) {
        window._pendingReportHtml = null;
        writeAndPrint(w);
        return;
    }

    // Pop-up was blocked after async generation: keep compiled HTML and offer immediate synchronous open/download
    const banner = document.createElement('div');
    banner.id = 'hywe-report-popup-banner';
    banner.style.cssText = 'position: fixed; bottom: 24px; left: 50%; transform: translateX(-50%); z-index: 10050; background: #1e293b; color: #fff; padding: 10px 14px; border-radius: 8px; box-shadow: 0 8px 24px rgba(0,0,0,0.25); display: flex; align-items: center; gap: 10px; font-family: system-ui, sans-serif; font-size: 12px; max-width: 92vw;';

    const msg = document.createElement('span');
    msg.textContent = 'Pop-up blocked — report ready:';
    banner.appendChild(msg);

    const openBtn = document.createElement('button');
    openBtn.type = 'button';
    openBtn.textContent = 'Open & Print';
    openBtn.style.cssText = 'background: #f59e0b; color: #18181b; border: none; border-radius: 4px; padding: 5px 10px; font-weight: 600; font-size: 11px; cursor: pointer;';
    openBtn.onclick = () => {
        const pending = window._pendingReportHtml;
        if (!pending) { banner.remove(); return; }
        let win = null;
        try { win = window.open('', '_blank'); } catch (_) { win = null; }
        if (win) {
            window._pendingReportHtml = null;
            banner.remove();
            win.document.open();
            win.document.write(pending);
            win.document.close();
            win.focus();
            setTimeout(() => win.print(), 600);
        } else {
            // Fallback to hidden iframe print if browser still blocks window.open
            const iframe = document.createElement('iframe');
            iframe.style.cssText = 'position: fixed; width: 0; height: 0; border: 0; visibility: hidden;';
            document.body.appendChild(iframe);
            iframe.contentDocument.open();
            iframe.contentDocument.write(pending);
            iframe.contentDocument.close();
            setTimeout(() => {
                iframe.contentWindow.focus();
                iframe.contentWindow.print();
                setTimeout(() => iframe.remove(), 1000);
            }, 400);
        }
    };
    banner.appendChild(openBtn);

    const dlBtn = document.createElement('button');
    dlBtn.type = 'button';
    dlBtn.textContent = 'Download HTML';
    dlBtn.style.cssText = 'background: rgba(255,255,255,0.14); color: #fff; border: 1px solid rgba(255,255,255,0.25); border-radius: 4px; padding: 5px 9px; font-size: 11px; cursor: pointer;';
    dlBtn.onclick = () => {
        const pending = window._pendingReportHtml;
        if (!pending) return;
        const blob = new Blob([pending], { type: 'text/html;charset=utf-8' });
        const url = URL.createObjectURL(blob);
        const a = document.createElement('a');
        a.href = url;
        a.download = 'hywe-report.html';
        a.click();
        setTimeout(() => URL.revokeObjectURL(url), 1000);
    };
    banner.appendChild(dlBtn);

    const closeBtn = document.createElement('button');
    closeBtn.type = 'button';
    closeBtn.textContent = '×';
    closeBtn.title = 'Dismiss';
    closeBtn.style.cssText = 'background: transparent; color: #94a3b8; border: none; font-size: 16px; line-height: 1; padding: 0 4px; cursor: pointer;';
    closeBtn.onclick = () => {
        window._pendingReportHtml = null;
        banner.remove();
    };
    banner.appendChild(closeBtn);

    document.body.appendChild(banner);
};

// --- On-Demand UI Catalog Translation (cached in localStorage by catalog hash) ---
window.translateMasterUiCatalog = async (apiUri, targetLang, masterJson, masterHash) => {
    if (!targetLang || targetLang === 'en') return "";
    const storageKey = `hywe_i18n_${targetLang}_${masterHash}`;
    try {
        const cached = localStorage.getItem(storageKey);
        if (cached) {
            JSON.parse(cached);
            return cached;
        }
    } catch (_) {}

    const makePrompt = (chunkJson) =>
        `Translate all JSON string values from English into "${targetLang}".\n` +
        `Rules:\n` +
        `1. Return ONLY valid JSON with the exact same keys as the input.\n` +
        `2. Keep placeholders like {0}, {1}, {2:F2}, {0:F0}, {0:F3} unchanged.\n` +
        `3. Keep "HYWE", "L{0}", "3D", "CSV", "PDF", "Hynteract" unchanged.\n` +
        `4. Keep UI button labels concise.\n\n` +
        chunkJson;

    const tryParseObj = (raw) => {
        if (!raw) return null;
        const cleaned = raw.replace(/^```[a-zA-Z]*\s*|\s*```$/g, "").trim();
        const start = cleaned.indexOf('{');
        const end = cleaned.lastIndexOf('}');
        if (start < 0 || end <= start) return null;
        try {
            const obj = JSON.parse(cleaned.slice(start, end + 1));
            if (obj && typeof obj === 'object' && !Array.isArray(obj)) return obj;
        } catch (_) {}
        return null;
    };

    const saveCache = (jsonText) => {
        try {
            const prefix = `hywe_i18n_${targetLang}_`;
            for (let i = localStorage.length - 1; i >= 0; i--) {
                const k = localStorage.key(i);
                if (k && k.startsWith(prefix) && k !== storageKey) localStorage.removeItem(k);
            }
            localStorage.setItem(storageKey, jsonText);
        } catch (_) {}
        return jsonText;
    };

    let masterObj = {};
    try { masterObj = JSON.parse(masterJson); } catch (_) { return ""; }
    const entries = Object.entries(masterObj);
    const chunkSize = 40;
    const chunks = [];
    for (let i = 0; i < entries.length; i += chunkSize) {
        chunks.push(JSON.stringify(Object.fromEntries(entries.slice(i, i + chunkSize))));
    }

    const translateChunk = async (chunkJson) => {
        if (typeof Translator !== 'undefined' && typeof Translator.availability === 'function' && sourceLang && sourceLang !== 'en') {
        try {
            const avail = await Translator.availability({ sourceLanguage: sourceLang, targetLanguage: 'en' });
            if (avail && avail !== 'unavailable') {
                const tr = await Translator.create({ sourceLanguage: sourceLang, targetLanguage: 'en' });
                try {
                    const tupleRx = /\(([0-9]+(?:\.[0-9]+)*)\/(\d+)\/([^/()]+)((?:\/[^/()]+)?)\)/g;
                    const labelSet = new Set();
                    for (const m of definition.matchAll(tupleRx)) {
                        const lbl = (m[3] || "").trim();
                        if (lbl) labelSet.add(lbl);
                    }
                    const labelMap = {};
                    for (const lbl of labelSet) {
                        const translated = (await tr.translate(lbl)).replace(/\//g, " ").replace(/[()]/g, "").trim();
                        if (translated) labelMap[lbl] = translated;
                    }
                    const enDef = definition.replace(tupleRx, (_, id, area, lbl, tail) => {
                        const cleanLbl = (lbl || "").trim();
                        return `(${id}/${area}/${labelMap[cleanLbl] || cleanLbl}${tail || ""})`;
                    });
                    const enDesc = description ? await tr.translate(description) : "";
                    const enTitle = explorationDescription ? await tr.translate(explorationDescription) : "";
                    return { ok: true, definition: enDef, description: enDesc, explorationDescription: enTitle, error: "" };
                } finally {
                    if (typeof tr.destroy === 'function') tr.destroy();
                }
            }
        } catch (_) {}
    }

    if (typeof LanguageModel !== 'undefined' && typeof LanguageModel.availability === 'function') {
            try {
                const opts = { expectedInputs: [{ type: 'text', languages: ['en'] }], expectedOutputs: [{ type: 'text', languages: [targetLang, 'en'] }] };
                const avail = await LanguageModel.availability(opts);
                if (avail !== 'unavailable') {
                    const session = await LanguageModel.create(opts);
                    try {
                        const raw = await session.prompt(makePrompt(chunkJson));
                        const parsed = tryParseObj(raw);
                        if (parsed) return parsed;
                    } finally {
                        if (typeof session.destroy === 'function') session.destroy();
                    }
                }
            } catch (_) {}
        }

        try {
            const res = await fetch(apiUri, {
                method: 'POST',
                headers: {
                    'Content-Type': 'application/json',
                    'X-Hywe-Key': 'hywe-hynteract'
                },
                body: JSON.stringify({ prompt: makePrompt(chunkJson), mode: "translate_ui", targetLang })
            });
            if (!res.ok) return null;
            const rawText = await res.text();
            let outer = {};
            try { outer = JSON.parse(rawText); } catch (_) {}
            return tryParseObj(outer.syntax || outer.translation || rawText);
        } catch (e) {
            console.error("UI translation chunk failed:", e);
            return null;
        }
    };

    const results = await Promise.all(chunks.map(translateChunk));
    const merged = {};
    for (const part of results) {
        if (part) Object.assign(merged, part);
    }
    if (Object.keys(merged).length > 0) {
        return saveCache(JSON.stringify(merged));
    }
    return "";
};

// --- External Services Interop ---
window.recordToHynteract = async (apiUri, payload) => {
    try {
        const enrichedPayload = { ...(payload || {}), website: "" };
        const response = await fetch(apiUri, {
            method: 'POST',
            headers: {
                'Content-Type': 'application/json',
                'X-Hywe-Key': 'hywe-hynteract'
            },
            body: JSON.stringify(enrichedPayload)
        });
        if (!response.ok) {
            const rawErr = await response.text();
            console.error("API Error:", rawErr);
            let errMsg = response.statusText;
            let errCode = "UNKNOWN_ERROR";
            try {
                const parsed = JSON.parse(rawErr);
                if (parsed.error) errMsg = parsed.error;
                if (parsed.code) errCode = parsed.code;
            } catch (_) {}
            return { ok: false, error: errMsg, code: errCode };
        }
        return { ok: true, error: "", code: "" };
    } catch (e) {
        console.error("Network/Fetch Error:", e);
        return { ok: false, error: "Network error while submitting to dataset. Please check your connection and try again.", code: "NETWORK_ERROR" };
    }
};

const HYWE_SYSTEM_PROMPT = `You translate architectural layout descriptions (from vague to detailed) into valid HYWE syntax.

Rules:
1. Output ONLY raw HYWE syntax on a single line (no markdown, no code fences, no explanation).
2. Each level starts with a marker and attributes:
   L0(Q=VRCCNE/L=0/W=30/H=20/X=1)... for an unbounded layout, or X=0 (e.g. L0(Q=VRCCNE/L=0/W=30/H=20/X=0)) when a site boundary or explicit site dimensions are requested. Do NOT invent non-rectangular O= coordinates; for rectangular WxH sites, omit O= or use O=0,0,W,0,W,H,0,H.
   Use L1(Q=VRCCNE/L=1/W=30/H=20)... for upper floors when multi-story is mentioned.
3. Inside each level, nodes are hierarchical tuples: (id/area/Label) or (id/area/Label/height).
   - id is a dot-separated path starting from 1 (e.g. 1, 1.1, 1.2, 1.1.1, 1.2.1).
   - area is a positive integer representing relative room weight (typically 4 to 30).
   - Label is a concise alphanumeric/space room name without slashes or parentheses.
4. Use N0(Q=VRCCNE/L=0/B=L0.1)(1/area/SubRoom)... only when sub-spaces are explicitly nested inside a host room.
5. If CURRENT HYWE SYNTAX is provided and the user asks to modify, add, resize, rename, or remove spaces, preserve the existing levels, attributes, and untouched rooms while applying their requested changes. If the user asks for a completely different building/layout, generate a fresh layout.
6. When the prompt is DETAILED, extract the exact rooms, areas, hierarchy, floors, and site W/H dimensions.
6. When the prompt is VAGUE, infer a realistic architectural program, logical circulation hierarchy, and balanced integer areas to fill in the blanks.

Examples:
Prompt: "Simple house with entry leading to living room and kitchen"
Output: L0(Q=VRCCNE/L=0/W=30/H=20)(1/8/Entry)(1.1/20/Living)(1.2/12/Kitchen)

Prompt: "Two story residence, ground floor living and dining with kitchen off dining, upper floor master suite with bath and two bedrooms"
Output: L0(Q=VRCCNE/L=0/W=30/H=20)(1/18/Living)(1.1/12/Dining)(1.1.1/10/Kitchen)L1(Q=VRCCNE/L=1/W=30/H=20)(1/16/MasterBed)(1.1/6/Ensuite)(1.2/12/Bedroom1)(1.3/12/Bedroom2)`;

function buildSystemPrompt(language) {
    if (!language || language === 'en') return HYWE_SYSTEM_PROMPT;
    return `${HYWE_SYSTEM_PROMPT}\n7. The user's active language is "${language}". Understand prompts in "${language}" (or mixed languages) and write room Label names in "${language}" (preserving Unicode letters/spaces, without slashes or parentheses), while keeping all HYWE syntax keywords (L0, L1, N0, Q=, L=, W=, H=, B=) unchanged.`;
}

function buildUserPromptWithContext(prompt, currentSyntax) {
    const cleanCurrent = (currentSyntax || "").trim();
    if (!cleanCurrent) return prompt;
    return `Current HYWE syntax:\n${cleanCurrent}\n\nUser request:\n${prompt}`;
}

const CHROME_AI_OPTIONS = {
    expectedInputs: [{ type: 'text', languages: ['en'] }],
    expectedOutputs: [{ type: 'text', languages: ['en'] }]
};

async function tryChromeBuiltInAI(prompt, dotNetRef, currentSyntax, language) {
    if (typeof LanguageModel === 'undefined' || typeof LanguageModel.availability !== 'function') {
        return null;
    }
    try {
        const langOpts = (!language || language === 'en')
            ? CHROME_AI_OPTIONS
            : { expectedInputs: [{ type: 'text', languages: [language, 'en'] }], expectedOutputs: [{ type: 'text', languages: [language, 'en'] }] };
        const availability = await LanguageModel.availability(langOpts);
        if (availability === 'unavailable') {
            return null;
        }
        const isDownloading = availability !== 'available';
        const session = await LanguageModel.create({
            ...langOpts,
            initialPrompts: [{ role: 'system', content: buildSystemPrompt(language) }],
            monitor(m) {
                if (!isDownloading) return;
                m.addEventListener('downloadprogress', (e) => {
                    if (e.total > 0) {
                        const pct = Math.min(100, Math.max(0, Math.round((e.loaded / e.total) * 100)));
                        console.info(`Hywe Built-in AI download: ${pct}%`);
                        if (dotNetRef) {
                            dotNetRef.invokeMethodAsync('OnDownloadProgress', pct >= 100 ? null : pct).catch(() => {});
                        }
                    }
                });
            }
        });
        try {
            const fullPrompt = buildUserPromptWithContext(prompt, currentSyntax);
            const raw = await session.prompt(fullPrompt);
            const syntax = (raw || "").replace(/^```[a-zA-Z]*\s*|\s*```$/g, "").trim();
            return syntax || null;
        } finally {
            if (typeof session.destroy === 'function') {
                session.destroy();
            }
        }
    } catch (e) {
        console.warn("Chrome Built-in AI unavailable or failed, falling back to Hynteract:", e);
        return null;
    }
}

async function translatePromptAndSyntaxToEnglish(prompt, currentSyntax, sourceLang) {
    const hasNonAscii = (s) => /[^\x00-\x7F]/.test(s || "");
    const effectiveLang = (sourceLang && sourceLang !== 'en') ? sourceLang : null;
    if (!effectiveLang && !hasNonAscii(prompt) && !hasNonAscii(currentSyntax)) {
        return { prompt, currentSyntax, translated: false };
    }
    if (typeof Translator === 'undefined' || typeof Translator.availability !== 'function') {
        return { prompt, currentSyntax, translated: false };
    }
    let srcLang = effectiveLang;
    if (!srcLang && typeof LanguageDetector !== 'undefined' && typeof LanguageDetector.create === 'function') {
        try {
            const detector = await LanguageDetector.create();
            try {
                const detected = await detector.detect(prompt || currentSyntax);
                if (detected && detected.length > 0 && detected[0].detectedLanguage && detected[0].detectedLanguage !== 'en') {
                    srcLang = detected[0].detectedLanguage.split('-')[0].toLowerCase();
                }
            } finally {
                if (typeof detector.destroy === 'function') detector.destroy();
            }
        } catch (_) {}
    }
    if (!srcLang || srcLang === 'en') {
        return { prompt, currentSyntax, translated: false };
    }

    const tupleRx = /\(([0-9]+(?:\.[0-9]+)*)\/(\d+)\/([^/()]+)((?:\/[^/()]+)?)\)/g;
    const collectNonAsciiLabels = (syn) => {
        const labelSet = new Set();
        if (!syn || !syn.trim()) return labelSet;
        for (const m of syn.matchAll(tupleRx)) {
            const lbl = (m[3] || "").trim();
            if (lbl && hasNonAscii(lbl)) labelSet.add(lbl);
        }
        return labelSet;
    };
    const applyLabelMap = (syn, labelMap) => {
        if (!syn || !syn.trim()) return syn || "";
        return syn.replace(tupleRx, (_, id, area, lbl, tail) => {
            const cleanLbl = (lbl || "").trim();
            return `(${id}/${area}/${labelMap[cleanLbl] || cleanLbl}${tail || ""})`;
        });
    };

    // 1. Cloudflare Worker translation proxy first (faster & works on all browsers)
    try {
        const i18nMod = await import('/scripts/i18n.js?v=17');
        const labelList = Array.from(collectNonAsciiLabels(currentSyntax));
        const items = {};
        if (prompt) items["__prompt__"] = prompt;
        labelList.forEach((lbl, idx) => { items[`l${idx}`] = lbl; });
        const workerOut = await i18nMod.translateMapViaWorker(srcLang, 'en', items);
        if (workerOut) {
            const enPrompt = workerOut["__prompt__"] ? workerOut["__prompt__"].trim() : prompt;
            const labelMap = {};
            labelList.forEach((lbl, idx) => {
                const tLbl = (workerOut[`l${idx}`] || "").replace(/\//g, " ").replace(/[()]/g, "").trim();
                if (tLbl) labelMap[lbl] = tLbl;
            });
            const enSyntax = applyLabelMap(currentSyntax, labelMap);
            return { prompt: enPrompt || prompt, currentSyntax: enSyntax, translated: true };
        }
    } catch (e) {
        console.warn("Worker input translation to English failed:", e);
    }

    // 2. Fallback to on-device Translator API
    if (typeof Translator !== 'undefined' && typeof Translator.availability === 'function') {
        try {
            const avail = await Translator.availability({ sourceLanguage: srcLang, targetLanguage: 'en' });
            if (avail && avail !== 'unavailable') {
                const tr = await Translator.create({ sourceLanguage: srcLang, targetLanguage: 'en' });
                try {
                    const enPrompt = prompt ? (await tr.translate(prompt)).trim() : "";
                    const labelSet = collectNonAsciiLabels(currentSyntax);
                    const labelMap = {};
                    for (const lbl of labelSet) {
                        const tLbl = (await tr.translate(lbl)).replace(/\//g, " ").replace(/[()]/g, "").trim();
                        if (tLbl) labelMap[lbl] = tLbl;
                    }
                    const enSyntax = applyLabelMap(currentSyntax, labelMap);
                    return { prompt: enPrompt || prompt, currentSyntax: enSyntax, translated: true };
                } finally {
                    if (typeof tr.destroy === 'function') tr.destroy();
                }
            }
        } catch (e) {
            console.warn("On-device input translation to English failed:", e);
        }
    }

    return { prompt, currentSyntax, translated: false };
}

window.generateFromHynteract = async (apiUri, prompt, dotNetRef = null, currentSyntax = "", language = "en") => {
    const enInput = await translatePromptAndSyntaxToEnglish(prompt, currentSyntax, language);
    const llmPrompt = enInput.prompt;
    const llmSyntax = enInput.currentSyntax;
    const llmLang = enInput.translated ? "en" : language;

    const localSyntax = await tryChromeBuiltInAI(llmPrompt, dotNetRef, llmSyntax, llmLang);
    if (localSyntax) {
        return {
            ok: true,
            kind: "syntax",
            syntax: localSyntax,
            title: "",
            answer: "",
            error: ""
        };
    }

    try {
        const response = await fetch(apiUri, {
            method: 'POST',
            headers: {
                'Content-Type': 'application/json',
                'X-Hywe-Key': 'hywe-hynteract'
            },
            body: JSON.stringify({ prompt: llmPrompt, currentSyntax: llmSyntax, language: llmLang })
        });
        const rawText = await response.text();
        let parsed = {};
        try { parsed = JSON.parse(rawText); } catch (_) {}

        if (!response.ok) {
            return {
                ok: false,
                kind: "error",
                syntax: "",
                answer: "",
                error: parsed.error || response.statusText || "Failed to generate layout syntax."
            };
        }
        const syntax = (parsed.syntax || parsed.definition || "").trim();
        const title = (parsed.title || parsed.weaveName || parsed.name || "").trim();
        const answer = (parsed.answer || parsed.reply || parsed.message || "").trim();
        if (!syntax && answer) {
            return {
                ok: true,
                kind: "answer",
                syntax: "",
                title: "",
                answer,
                error: ""
            };
        }
        return {
            ok: true,
            kind: "syntax",
            syntax,
            title,
            answer,
            error: ""
        };
    } catch (e) {
        console.error("Hynteract Generate Error:", e);
        return {
            ok: false,
            kind: "error",
            syntax: "",
            answer: "",
            error: "Network error while contacting Hynteract generator. Please check your connection."
        };
    }
};

window.translateHynteractToEnglish = async (apiUri, definition, description, explorationDescription, sourceLang) => {
    const translatePrompt =
        `Translate the following HYWE submission from "${sourceLang || 'auto'}" to English.\n` +
        `Rules:\n` +
        `1. Return ONLY valid JSON with keys: "definition", "description", "explorationDescription".\n` +
        `2. In "definition", translate ONLY the room label names inside (id/area/Label) tuples to concise English architectural names (no slashes or parentheses). Keep ALL markers (L0, L1, N0, Q=, L=, W=, H=, B=), node ids, and area numbers identical.\n` +
        `3. Translate "description" and "explorationDescription" into natural English.\n\n` +
        `Input JSON:\n${JSON.stringify({ definition, description, explorationDescription })}`;

    const tryParseResult = (raw) => {
        if (!raw) return null;
        const cleaned = raw.replace(/^```[a-zA-Z]*\s*|\s*```$/g, "").trim();
        try {
            const obj = JSON.parse(cleaned);
            if (obj && typeof obj.definition === 'string' && typeof obj.description === 'string' && typeof obj.explorationDescription === 'string') {
                return obj;
            }
        } catch (_) {}
        return null;
    };

    if (typeof Translator !== 'undefined' && typeof Translator.availability === 'function' && sourceLang && sourceLang !== 'en') {
        try {
            const avail = await Translator.availability({ sourceLanguage: sourceLang, targetLanguage: 'en' });
            if (avail && avail !== 'unavailable') {
                const tr = await Translator.create({ sourceLanguage: sourceLang, targetLanguage: 'en' });
                try {
                    const tupleRx = /\(([0-9]+(?:\.[0-9]+)*)\/(\d+)\/([^/()]+)((?:\/[^/()]+)?)\)/g;
                    const labelSet = new Set();
                    for (const m of definition.matchAll(tupleRx)) {
                        const lbl = (m[3] || "").trim();
                        if (lbl) labelSet.add(lbl);
                    }
                    const labelMap = {};
                    for (const lbl of labelSet) {
                        const translated = (await tr.translate(lbl)).replace(/\//g, " ").replace(/[()]/g, "").trim();
                        if (translated) labelMap[lbl] = translated;
                    }
                    const enDef = definition.replace(tupleRx, (_, id, area, lbl, tail) => {
                        const cleanLbl = (lbl || "").trim();
                        return `(${id}/${area}/${labelMap[cleanLbl] || cleanLbl}${tail || ""})`;
                    });
                    const enDesc = description ? await tr.translate(description) : "";
                    const enTitle = explorationDescription ? await tr.translate(explorationDescription) : "";
                    return { ok: true, definition: enDef, description: enDesc, explorationDescription: enTitle, error: "" };
                } finally {
                    if (typeof tr.destroy === 'function') tr.destroy();
                }
            }
        } catch (_) {}
    }

    if (typeof LanguageModel !== 'undefined' && typeof LanguageModel.availability === 'function') {
        try {
            const avail = await LanguageModel.availability(CHROME_AI_OPTIONS);
            if (avail !== 'unavailable') {
                const session = await LanguageModel.create(CHROME_AI_OPTIONS);
                try {
                    const raw = await session.prompt(translatePrompt);
                    const parsed = tryParseResult(raw);
                    if (parsed) return { ok: true, ...parsed, error: "" };
                } finally {
                    if (typeof session.destroy === 'function') session.destroy();
                }
            }
        } catch (_) {}
    }

    try {
        const response = await fetch(apiUri, {
            method: 'POST',
            headers: {
                'Content-Type': 'application/json',
                'X-Hywe-Key': 'hywe-hynteract'
            },
            body: JSON.stringify({ prompt: translatePrompt, currentSyntax: definition, mode: "translate_en", sourceLang })
        });
        if (!response.ok) {
            return { ok: false, definition: "", description: "", explorationDescription: "", error: "Translation service failed before recording to Hynteract." };
        }
        const rawText = await response.text();
        let outer = {};
        try { outer = JSON.parse(rawText); } catch (_) {}
        const candidate = outer.definition ? outer : (tryParseResult(outer.syntax) || tryParseResult(rawText));
        if (candidate && candidate.definition) {
            return {
                ok: true,
                definition: candidate.definition,
                description: candidate.description || description,
                explorationDescription: candidate.explorationDescription || explorationDescription,
                error: ""
            };
        }
        return { ok: false, definition: "", description: "", explorationDescription: "", error: "Could not translate entry to English before recording to Hynteract." };
    } catch (e) {
        return { ok: false, definition: "", description: "", explorationDescription: "", error: "Network error while translating entry to English for Hynteract." };
    }
};

window.translateGalleryEntryFromEnglish = async (apiUri, definition, name, targetLang) => {
    if (!targetLang || targetLang === 'en') {
        return { ok: true, definition, name, error: "" };
    }
    const prompt =
        `Translate the following English HYWE entry into "${targetLang}".\n` +
        `Rules:\n` +
        `1. Return ONLY valid JSON with keys: "definition", "name".\n` +
        `2. In "definition", translate ONLY the room label names inside (id/area/Label) tuples into concise "${targetLang}" architectural names (no slashes or parentheses). Keep ALL markers (L0, L1, N0, Q=, L=, W=, H=, B=), node ids, and area numbers identical.\n` +
        `3. Translate "name" into natural "${targetLang}".\n\n` +
        `Input JSON:\n${JSON.stringify({ definition, name })}`;

    const tryParse = (raw) => {
        if (!raw) return null;
        const cleaned = raw.replace(/^```[a-zA-Z]*\s*|\s*```$/g, "").trim();
        try {
            const obj = JSON.parse(cleaned);
            if (obj && typeof obj.definition === 'string') return obj;
        } catch (_) {}
        return null;
    };

    try {
        const response = await fetch(apiUri, {
            method: 'POST',
            headers: {
                'Content-Type': 'application/json',
                'X-Hywe-Key': 'hywe-hynteract'
            },
            body: JSON.stringify({ prompt, currentSyntax: definition, mode: "translate_from_en", targetLang })
        });
        if (!response.ok) return { ok: false, definition, name, error: "" };
        const rawText = await response.text();
        let outer = {};
        try { outer = JSON.parse(rawText); } catch (_) {}
        const candidate = outer.definition ? outer : (tryParse(outer.syntax) || tryParse(rawText));
        if (candidate && candidate.definition) {
            return { ok: true, definition: candidate.definition, name: candidate.name || name, error: "" };
        }
    } catch (_) {}
    return { ok: false, definition, name, error: "" };
};

window.fetchHFGallery = async () => {
    try {
        const url = `https://hynteract.vercel.app/api/gallery`;
        const res = await fetch(url);
        if (!res.ok) throw new Error("Failed to fetch gallery");
        const data = await res.json();
        return data.entries || [];
    } catch (e) {
        console.error("Network/Fetch Error:", e);
        return [];
    }
};

window.fetchGalleryDefinition = async (rowIdx) => {
    try {
        const url = `https://datasets-server.huggingface.co/rows?dataset=vykrum%2Fhywe-spatial-dataset&config=default&split=train&offset=${rowIdx}&length=1`;
        const res = await fetch(url);
        if (!res.ok) throw new Error("Failed to fetch specific definition");
        const data = await res.json();
        if (data && data.rows && data.rows.length > 0) {
            return data.rows[0].row.definition || "";
        }
        return "";
    } catch (e) {
        console.error("Network/Fetch Error for definition:", e);
        return "";
    }
};

// --- Hymap Iframe Communication ---
window.addEventListener('message', function (event) {
    if (event.data && event.data.type === 'MAP_LOCKED_DATA') {
        const input = document.getElementById('hymap-data');
        const trigger = document.getElementById('hymap-trigger');
        if (input && trigger) {
            input.value = JSON.stringify(event.data);
            trigger.click();
        }
    }
});

// --- Blazor Application Registrations ---
window.registerUndoRedo = function (dotnetRef) {
    window._undoRedoDotNet = dotnetRef;
};

window.registerHashChange = function (dotnetRef) {
    window._hashChangeDotNet = dotnetRef;
    if (!window._hashChangeListenerRegistered) {
        window._hashChangeListenerRegistered = true;
        window.addEventListener('hashchange', function () {
            if (!window._hashChangeDotNet) return;
            const hash = window.getUrlHash();
            window._hashChangeDotNet.invokeMethodAsync('HandleHashChange', hash);
        });
    }
};

// --- PWA & Privacy Detection ---
window.registerPwaInstall = function (dotnetRef) {
    window.hywePwaDotNetRef = dotnetRef;
    if (window.hyweDeferredPrompt) dotnetRef.invokeMethodAsync('SetInstallPromptAvailable', true);

    if (window.matchMedia('(display-mode: standalone)').matches || window.navigator.standalone === true) {
        dotnetRef.invokeMethodAsync('SetIsStandalone', true);
        dotnetRef.invokeMethodAsync('SetInstallPromptAvailable', false);
        dotnetRef.invokeMethodAsync('SetPrivacyAlert', false);
        return;
    }
    
    dotnetRef.invokeMethodAsync('SetIsStandalone', false);

    async function checkPrivacy() {
        let isPrivacy = false;
        try {
            const ua = navigator.userAgent.toLowerCase();
            if (navigator.brave && await navigator.brave.isBrave()) isPrivacy = true;
            else if (ua.includes('duckduckgo') || ua.includes('ddg')) isPrivacy = true;
            if (navigator.storage && navigator.storage.estimate) {
                const { quota } = await navigator.storage.estimate();
                if (quota && quota < 120000000) isPrivacy = true; 
            }
        } catch(e) {}
        if (isPrivacy) dotnetRef.invokeMethodAsync('SetPrivacyAlert', true);
    }
    checkPrivacy();

    window.addEventListener('appinstalled', () => {
        dotnetRef.invokeMethodAsync('SetInstallPromptAvailable', false);
        dotnetRef.invokeMethodAsync('SetPrivacyAlert', false);
        window.hyweDeferredPrompt = null;
    });
};

window.triggerPwaInstall = async function () {
    if (!window.hyweDeferredPrompt) return false;
    window.hyweDeferredPrompt.prompt();
    const { outcome } = await window.hyweDeferredPrompt.userChoice;
    window.hyweDeferredPrompt = null;
    return outcome === 'accepted';
};

// --- Touch Device Haptics ---
window.vibrateHaptic = function (pattern) {
    if (typeof navigator !== 'undefined' && navigator.vibrate) {
        try {
            if (typeof pattern === 'string') {
                switch (pattern) {
                    case 'tick': case 'snap': navigator.vibrate(8); break;
                    case 'dragStart': navigator.vibrate(12); break;
                    case 'select': navigator.vibrate(15); break;
                    case 'drop': case 'success': navigator.vibrate([15, 35, 20]); break;
                    case 'delete': case 'warning': navigator.vibrate([25, 40, 25]); break;
                    default: navigator.vibrate(10); break;
                }
            } else {
                navigator.vibrate(pattern);
            }
        } catch (_) { }
    }
};
window.triggerHaptic = window.vibrateHaptic;

// --- Global Keyboard Shortcuts ---
document.addEventListener('keydown', function (e) {
    if (!window._undoRedoDotNet) return;
    const isCtrlOrCmd = e.ctrlKey || e.metaKey;
    if (isCtrlOrCmd && e.key === 'Enter') {
        e.preventDefault();
        window._undoRedoDotNet.invokeMethodAsync('HandleStartHyweave');
        return;
    }
    const tag = e.target.tagName;
    if (tag === 'INPUT' || tag === 'TEXTAREA') return;
    if (e.ctrlKey && !e.shiftKey && e.key === 'z') { 
        e.preventDefault();
        window._undoRedoDotNet.invokeMethodAsync('HandleUndo'); 
    } else if ((e.ctrlKey && e.key === 'y') || (e.ctrlKey && e.shiftKey && e.key === 'z')) { 
        e.preventDefault();
        window._undoRedoDotNet.invokeMethodAsync('HandleRedo'); 
    }
});


// --- Suppress Touch Selection Caret Handles on Node Inputs ---
document.addEventListener('selectionchange', function () {
    const active = document.activeElement;
    if (active && active.classList && (active.classList.contains('nodename') || active.classList.contains('nodeweight'))) {
        const sel = window.getSelection();
        if (sel && sel.rangeCount > 0 && !sel.isCollapsed) {
            sel.collapseToEnd();
        }
    }
});

// --- Lazy-Load WebGPU Runtime on First 3D View ---
window._webGpuLoadPromise = null;
window.ensureWebGpuLoaded = function () {
    if (typeof window.registerWebGPUShaders === "function") {
        return Promise.resolve();
    }
    if (!window._webGpuLoadPromise) {
        window._webGpuLoadPromise = new Promise((resolve, reject) => {
            const s = document.createElement("script");
            s.src = "scripts/webgpu.js";
            s.onload = () => resolve();
            s.onerror = (err) => {
                window._webGpuLoadPromise = null;
                reject(err);
            };
            document.body.appendChild(s);
        });
    }
    return window._webGpuLoadPromise;
};

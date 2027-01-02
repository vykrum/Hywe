// --- Global Shader Storage ---
window._gpuShaders = window._gpuShaders || { compute: "", render: "", post: "" };
window.registerWebGPUShaders = (c, r, p) => { 
    console.log("WebGPU: Shaders registered.");
    window._gpuShaders.compute = c; 
    window._gpuShaders.render = r; 
    window._gpuShaders.post = p; 
};

let _gpuCache = { 
    adapter: null, 
    device: null,
    pipelines: null,
    pipelinesKey: null,
    lastCamera: {
        ry: 0,
        rx: Math.PI / 6,
        zoom: 3
    },
    lastProjId: null,
    lastCenter: null,
    lastScale: null
};

window.disposeWebGPU = (canvasId) => {
    const canvas = document.getElementById(canvasId);
    if (!canvas || !canvas._wgpuState) return;

    if (canvas._drawLoopId) {
        cancelAnimationFrame(canvas._drawLoopId);
        canvas._drawLoopId = null;
    }

    const state = canvas._wgpuState;
    if (state.facePosBuffer) state.facePosBuffer.destroy();
    if (state.faceColBuffer) state.faceColBuffer.destroy();
    if (state.edgePosBuffer) state.edgePosBuffer.destroy();
    if (state.edgeColBuffer) state.edgeColBuffer.destroy();
    if (state.triInputBuffer) state.triInputBuffer.destroy();
    if (state.wallInputBuffer) state.wallInputBuffer.destroy();
    if (state.computeUniformBuffer) state.computeUniformBuffer.destroy();
    if (state.uniformBuffer) state.uniformBuffer.destroy();
    
    if (state.msaaColorTexture) state.msaaColorTexture.destroy();
    if (state.resolvedColorTexture) state.resolvedColorTexture.destroy();
    if (state.msaaDepthTexture) state.msaaDepthTexture.destroy();

    canvas._wgpuState = null;
};

window.isWebGpuCanvasCurrent = (canvasId, renderKey) => {
    const canvas = document.getElementById(canvasId);
    return !!(canvas && canvas._renderKey === renderKey);
};

window.initWebGPUExtrudedPolygons = async (canvasId, meshes, colors, heights, baseHeights, edgePolygons, centroids, externalProj, viewLocked, renderKey) => {
    console.log("WebGPU: Initializing for", canvasId);
    
    const computeWgsl = window._gpuShaders.compute;
    const wgslShaders = window._gpuShaders.render;
    const postProcessWgsl = window._gpuShaders.post;

    if (!computeWgsl || !wgslShaders) {
        console.error("WebGPU: Shaders not registered yet!");
        return;
    }

    const canvas = document.getElementById(canvasId);
    if (!canvas) return;

    if (canvas._isInitializing) return;
    canvas._isInitializing = true;

    try {
        if (canvas._drawLoopId) {
            cancelAnimationFrame(canvas._drawLoopId);
        }
        window.disposeWebGPU(canvasId);

        if (!navigator.gpu) {
            console.error("WebGPU: Not supported by browser.");
            const ctx = canvas.getContext('2d');
            if (ctx) {
                canvas.width = canvas.clientWidth || 600;
                canvas.height = canvas.clientHeight || 400;
                ctx.fillStyle = "#fcfcfc"; ctx.fillRect(0, 0, canvas.width, canvas.height);
                ctx.textAlign = "center";
                
                // Primary message
                ctx.fillStyle = "#333";
                ctx.font = "600 20px 'Outfit', sans-serif";
                ctx.fillText("Please use a compatible browser", canvas.width / 2, canvas.height / 2 - 15);
                
                // Secondary technical detail
                ctx.fillStyle = "#dc3545";
                ctx.font = "14px 'Outfit', sans-serif";
                ctx.fillText("WebGPU is not enabled in this browser", canvas.width / 2, canvas.height / 2 + 15);
            }
            return;
        }

        if (!_gpuCache.device) {
            _gpuCache.adapter = await navigator.gpu.requestAdapter();
            if (!_gpuCache.adapter) throw new Error("No GPU adapter found");
            _gpuCache.device = await _gpuCache.adapter.requestDevice();
            
            _gpuCache.device.lost.then((info) => {
                console.warn(`WebGPU device was lost: ${info.message}`);
                _gpuCache.device = null;
                _gpuCache.adapter = null;
                _gpuCache.pipelines = null;
                _gpuCache.pipelinesKey = null;
            });
        }
        const device = _gpuCache.device;

    const context = canvas.getContext('webgpu');
    const presentationFormat = navigator.gpu.getPreferredCanvasFormat();

    canvas.width = canvas.clientWidth || 600;
    canvas.height = canvas.clientHeight || 400;
    canvas.style.touchAction = 'none';

    context.configure({
        device,
        format: presentationFormat,
        alphaMode: 'opaque',
    });

    canvas._viewLocked = !!viewLocked;
    canvas._renderKey = renderKey;
    canvas._geoData = { meshes, colors, heights, baseHeights, edgePolygons, centroids, externalProj };

    let minX = Infinity, maxX = -Infinity, minY = Infinity, maxY = -Infinity;
    meshes.forEach(mesh => mesh.forEach(tri =>
        tri.forEach(([x, y]) => {
            minX = Math.min(minX, x); maxX = Math.max(maxX, x);
            minY = Math.min(minY, y); maxY = Math.max(maxY, y);
        })
    ));

    const computedCx = (minX === Infinity) ? 0 : (minX + maxX) / 2;
    const computedCy = (minY === Infinity) ? 0 : (minY + maxY) / 2;
    const maxDim = Math.max(maxX - minX, maxY - minY);
    const computedScaleXY = (maxDim > 0) ? 2 / maxDim : 1;
    const computedScaleZ = computedScaleXY;

    if (!_gpuCache.lastCenter || Math.abs(_gpuCache.lastCenter.cx - computedCx) > 10.0 || Math.abs(_gpuCache.lastCenter.cy - computedCy) > 10.0) {
        _gpuCache.lastCenter = { cx: computedCx, cy: computedCy };
        _gpuCache.lastScale = { scaleXY: computedScaleXY, scaleZ: computedScaleZ };
    }

    const cx = _gpuCache.lastCenter.cx;
    const cy = _gpuCache.lastCenter.cy;
    const scaleXY = _gpuCache.lastScale.scaleXY;
    const scaleZ = _gpuCache.lastScale.scaleZ;

    let numTris = 0;
    meshes.forEach(tris => numTris += tris.length);
    let numWalls = 0;
    if (edgePolygons) edgePolygons.forEach(poly => numWalls += poly.length);

    const triInputData = new Float32Array(numTris * 12);
    const wallInputData = new Float32Array(numWalls * 12);

    let tIdx = 0;
    meshes.forEach((tris, i) => {
        const c = (colors && colors[i]) ? colors[i] : [0.8, 0.8, 0.8];
        const h = (heights?.[i] ?? 1.0) * scaleZ;
        const bh = (baseHeights?.[i] ?? 0.0) * scaleZ;
        for (let j=0; j<tris.length; j++) {
            const tri = tris[j];
            triInputData[tIdx++] = tri[0][0]; triInputData[tIdx++] = tri[0][1];
            triInputData[tIdx++] = tri[1][0]; triInputData[tIdx++] = tri[1][1];
            triInputData[tIdx++] = tri[2][0]; triInputData[tIdx++] = tri[2][1];
            triInputData[tIdx++] = c[0]; triInputData[tIdx++] = c[1]; triInputData[tIdx++] = c[2];
            triInputData[tIdx++] = bh; triInputData[tIdx++] = h;
            triInputData[tIdx++] = c[3] !== undefined ? c[3] : 1.0;
        }
    });

    let wIdx = 0;
    if (edgePolygons) {
        edgePolygons.forEach((poly, i) => {
            const c = (colors && colors[i]) ? colors[i] : [0.5, 0.5, 0.5];
            const h = (heights?.[i] ?? 1.0) * scaleZ;
            const bh = (baseHeights?.[i] ?? 0.0) * scaleZ;
            for (let j=0; j<poly.length; j++) {
                const p1 = poly[j];
                const p2 = poly[(j+1)%poly.length];
                wallInputData[wIdx++] = p1[0]; wallInputData[wIdx++] = p1[1];
                wallInputData[wIdx++] = p2[0]; wallInputData[wIdx++] = p2[1];
                wallInputData[wIdx++] = c[0]; wallInputData[wIdx++] = c[1]; wallInputData[wIdx++] = c[2];
                wallInputData[wIdx++] = bh; wallInputData[wIdx++] = h;
                wallInputData[wIdx++] = c[3] !== undefined ? c[3] : 1.0;
                wIdx += 2; // Padding to 12 floats
            }
        });
    }

    const getStorageBuffer = (data, minSize) => {
        let size = data.byteLength;
        if (size === 0) size = minSize || 16;
        size = Math.ceil(size / 4) * 4; 
        const buf = device.createBuffer({ size, usage: GPUBufferUsage.STORAGE | GPUBufferUsage.COPY_DST });
        if (data.byteLength > 0) device.queue.writeBuffer(buf, 0, data);
        return buf;
    };

    const triInputBuffer = getStorageBuffer(triInputData);
    const wallInputBuffer = getStorageBuffer(wallInputData);

    const computeUniformData = new ArrayBuffer(48);
    const cuF32 = new Float32Array(computeUniformData);
    const cuU32 = new Uint32Array(computeUniformData);
    cuF32[0] = cx; cuF32[1] = cy; cuF32[2] = scaleXY; cuF32[3] = scaleZ;
    const lightDir = [0.5, 0.3, 0.8];
    const lenL = Math.sqrt(lightDir[0]*lightDir[0] + lightDir[1]*lightDir[1] + lightDir[2]*lightDir[2]);
    cuF32[4] = lightDir[0]/lenL; cuF32[5] = lightDir[1]/lenL; cuF32[6] = lightDir[2]/lenL; 
    cuU32[7] = numTris; cuU32[8] = numWalls;

    const computeUniformBuffer = device.createBuffer({ size: 48, usage: GPUBufferUsage.UNIFORM | GPUBufferUsage.COPY_DST });
    device.queue.writeBuffer(computeUniformBuffer, 0, computeUniformData);

    const totalFaceVertices = numTris * 6 + numWalls * 6;
    const facePosBuffer = device.createBuffer({ size: Math.max(16, totalFaceVertices * 3 * 4), usage: GPUBufferUsage.VERTEX | GPUBufferUsage.STORAGE });
    const faceColBuffer = device.createBuffer({ size: Math.max(16, totalFaceVertices * 4 * 4), usage: GPUBufferUsage.VERTEX | GPUBufferUsage.STORAGE });

    const totalEdgeVertices = numWalls * 8;
    const edgePosBuffer = device.createBuffer({ size: Math.max(16, totalEdgeVertices * 3 * 4), usage: GPUBufferUsage.VERTEX | GPUBufferUsage.STORAGE });
    const edgeColBuffer = device.createBuffer({ size: Math.max(16, totalEdgeVertices * 4 * 4), usage: GPUBufferUsage.VERTEX | GPUBufferUsage.STORAGE });

    const shaderKey = `${presentationFormat}|${computeWgsl.length}|${wgslShaders.length}|${postProcessWgsl.length}`;
    if (!_gpuCache.pipelines || _gpuCache.pipelinesKey !== shaderKey) {
        const computeModule = device.createShaderModule({ code: computeWgsl });
        const computeBindGroupLayout = device.createBindGroupLayout({
            entries: [
                { binding: 0, visibility: GPUShaderStage.COMPUTE, buffer: { type: "uniform" } },
                { binding: 1, visibility: GPUShaderStage.COMPUTE, buffer: { type: "read-only-storage" } },
                { binding: 2, visibility: GPUShaderStage.COMPUTE, buffer: { type: "read-only-storage" } },
                { binding: 3, visibility: GPUShaderStage.COMPUTE, buffer: { type: "storage" } },
                { binding: 4, visibility: GPUShaderStage.COMPUTE, buffer: { type: "storage" } },
                { binding: 5, visibility: GPUShaderStage.COMPUTE, buffer: { type: "storage" } },
                { binding: 6, visibility: GPUShaderStage.COMPUTE, buffer: { type: "storage" } },
            ]
        });
        const computeLayout = device.createPipelineLayout({ bindGroupLayouts: [computeBindGroupLayout] });
        const computePipelineTris = device.createComputePipeline({
            layout: computeLayout,
            compute: { module: computeModule, entryPoint: 'computeTris' },
        });
        const computePipelineWalls = device.createComputePipeline({
            layout: computeLayout,
            compute: { module: computeModule, entryPoint: 'computeWalls' },
        });

        const shaderModule = device.createShaderModule({ code: wgslShaders });
        const bindGroupLayout = device.createBindGroupLayout({
            entries: [{ binding: 0, visibility: GPUShaderStage.VERTEX, buffer: { type: "uniform" } }]
        });
        const renderLayout = device.createPipelineLayout({ bindGroupLayouts: [bindGroupLayout] });
        const vertexBuffers = [
            { arrayStride: 12, attributes: [{ shaderLocation: 0, offset: 0, format: 'float32x3' }] },
            { arrayStride: 16, attributes: [{ shaderLocation: 1, offset: 0, format: 'float32x4' }] }
        ];
        const blend = {
            color: { srcFactor: 'src-alpha', dstFactor: 'one-minus-src-alpha', operation: 'add' },
            alpha: { srcFactor: 'one', dstFactor: 'one-minus-src-alpha', operation: 'add' },
        };
        const facePipeline = device.createRenderPipeline({
            layout: renderLayout,
            vertex: { module: shaderModule, entryPoint: 'vs_main', buffers: vertexBuffers },
            fragment: { module: shaderModule, entryPoint: 'fs_main', targets: [{ format: presentationFormat, blend }] },
            primitive: { topology: 'triangle-list' },
            depthStencil: { depthWriteEnabled: true, depthCompare: 'less', format: 'depth32float', depthBias: 2, depthBiasSlopeScale: 2.0 },
            multisample: { count: 4 },
        });
        const edgePipeline = device.createRenderPipeline({
            layout: renderLayout,
            vertex: { module: shaderModule, entryPoint: 'vs_main', buffers: vertexBuffers },
            fragment: { module: shaderModule, entryPoint: 'fs_main', targets: [{ format: presentationFormat, blend }] },
            primitive: { topology: 'line-list' },
            depthStencil: { depthWriteEnabled: true, depthCompare: 'less', format: 'depth32float' },
            multisample: { count: 4 },
        });

        const postModule = device.createShaderModule({ code: postProcessWgsl });
        const postBindGroupLayout = device.createBindGroupLayout({
            entries: [
                { binding: 0, visibility: GPUShaderStage.FRAGMENT, texture: { sampleType: 'float', viewDimension: '2d' } },
                { binding: 1, visibility: GPUShaderStage.FRAGMENT, texture: { sampleType: 'depth', viewDimension: '2d', multisampled: true } },
                { binding: 2, visibility: GPUShaderStage.FRAGMENT, sampler: { type: 'filtering' } },
            ]
        });
        const postPipeline = device.createRenderPipeline({
            layout: device.createPipelineLayout({ bindGroupLayouts: [postBindGroupLayout] }),
            vertex: { module: postModule, entryPoint: 'vs_post' },
            fragment: { module: postModule, entryPoint: 'fs_post', targets: [{ format: presentationFormat }] },
            primitive: { topology: 'triangle-list' }
        });
        const linearSampler = device.createSampler({ magFilter: 'linear', minFilter: 'linear' });

        _gpuCache.pipelines = {
            computeBindGroupLayout, computePipelineTris, computePipelineWalls,
            bindGroupLayout, facePipeline, edgePipeline,
            postBindGroupLayout, postPipeline, linearSampler
        };
        _gpuCache.pipelinesKey = shaderKey;
    }

    const {
        computeBindGroupLayout, computePipelineTris, computePipelineWalls,
        bindGroupLayout, facePipeline, edgePipeline,
        postBindGroupLayout, postPipeline, linearSampler
    } = _gpuCache.pipelines;

    const computeBindGroup = device.createBindGroup({
        layout: computeBindGroupLayout,
        entries: [
            { binding: 0, resource: { buffer: computeUniformBuffer } },
            { binding: 1, resource: { buffer: triInputBuffer } },
            { binding: 2, resource: { buffer: wallInputBuffer } },
            { binding: 3, resource: { buffer: facePosBuffer } },
            { binding: 4, resource: { buffer: faceColBuffer } },
            { binding: 5, resource: { buffer: edgePosBuffer } },
            { binding: 6, resource: { buffer: edgeColBuffer } },
        ]
    });

    const computeEncoder = device.createCommandEncoder();
    const computePass = computeEncoder.beginComputePass();
    computePass.setBindGroup(0, computeBindGroup);
    if (numTris > 0) {
        computePass.setPipeline(computePipelineTris);
        computePass.dispatchWorkgroups(Math.ceil(numTris / 64));
    }
    if (numWalls > 0) {
        computePass.setPipeline(computePipelineWalls);
        computePass.dispatchWorkgroups(Math.ceil(numWalls / 64));
    }
    computePass.end();
    device.queue.submit([computeEncoder.finish()]);

    const uniformBuffer = device.createBuffer({ size: 128, usage: GPUBufferUsage.UNIFORM | GPUBufferUsage.COPY_DST });
    const bindGroup = device.createBindGroup({
        layout: bindGroupLayout,
        entries: [{ binding: 0, resource: { buffer: uniformBuffer } }]
    });

    // Pre-record static face draw commands into a GPURenderBundle to cut per-frame CPU overhead.
    let faceBundle = null;
    if (totalFaceVertices > 0) {
        const bundleEncoder = device.createRenderBundleEncoder({
            colorFormats: [presentationFormat],
            depthStencilFormat: 'depth32float',
            sampleCount: 4,
        });
        bundleEncoder.setBindGroup(0, bindGroup);
        bundleEncoder.setPipeline(facePipeline);
        bundleEncoder.setVertexBuffer(0, facePosBuffer);
        bundleEncoder.setVertexBuffer(1, faceColBuffer);
        bundleEncoder.draw(totalFaceVertices);
        faceBundle = bundleEncoder.finish();
    }

    canvas._wgpuState = {
        device, context, presentationFormat,
        facePosBuffer, faceColBuffer, edgePosBuffer, edgeColBuffer,
        triInputBuffer, wallInputBuffer, computeUniformBuffer,
        uniformBuffer, facePipeline, edgePipeline, bindGroup, faceBundle,
        postPipeline, postBindGroupLayout, linearSampler,
        totalFaceVertices, totalEdgeVertices, lastW: 0, lastH: 0
    };

    canvas._needsRedraw = true;

    canvas._cam_ry = _gpuCache.lastCamera.ry; 
    canvas._cam_rx = _gpuCache.lastCamera.rx; 
    canvas._cam_zoom = _gpuCache.lastCamera.zoom;

    let dragging = false, lx = 0, ly = 0;
    let activePointers = [];
    let lastPinchDist = 0;
    
    if (!canvas._listenersAdded) {
        canvas.addEventListener("pointerdown", e => {
            if (canvas._viewLocked) return;
            activePointers.push(e);
            
            if (activePointers.length === 1) {
                dragging = true;
                lx = e.clientX;
                ly = e.clientY;
            } else if (activePointers.length === 2) {
                dragging = false;
                lastPinchDist = Math.hypot(
                    activePointers[0].clientX - activePointers[1].clientX,
                    activePointers[0].clientY - activePointers[1].clientY
                );
            }
            canvas.setPointerCapture(e.pointerId);
        });
        
        canvas.addEventListener("pointerup", e => {
            activePointers = activePointers.filter(p => p.pointerId !== e.pointerId);
            if (activePointers.length === 1) {
                dragging = true;
                lx = activePointers[0].clientX;
                ly = activePointers[0].clientY;
            } else if (activePointers.length === 0) {
                dragging = false;
            }
            canvas.releasePointerCapture(e.pointerId);
        });
        
        canvas.addEventListener("pointercancel", e => {
            activePointers = activePointers.filter(p => p.pointerId !== e.pointerId);
            if (activePointers.length === 1) {
                dragging = true;
                lx = activePointers[0].clientX;
                ly = activePointers[0].clientY;
            } else if (activePointers.length === 0) {
                dragging = false;
            }
            canvas.releasePointerCapture(e.pointerId);
        });
        
        canvas.addEventListener("pointermove", e => {
            if (canvas._viewLocked) return;
            const index = activePointers.findIndex(p => p.pointerId === e.pointerId);
            if (index !== -1) activePointers[index] = e;

            if (activePointers.length === 2) {
                const dist = Math.hypot(
                    activePointers[0].clientX - activePointers[1].clientX,
                    activePointers[0].clientY - activePointers[1].clientY
                );
                const delta = lastPinchDist - dist;
                canvas._cam_zoom = Math.min(Math.max(canvas._cam_zoom + delta * 0.01, 1.5), 10);
                _gpuCache.lastCamera.zoom = canvas._cam_zoom;
                canvas._needsRedraw = true;
                lastPinchDist = dist;
            } else if (activePointers.length === 1 && dragging) {
                canvas._cam_ry -= (e.clientX - lx) * 0.01;
                canvas._cam_rx = Math.min(Math.max(canvas._cam_rx + (e.clientY - ly) * 0.01, 0.01), Math.PI/2 - 0.01);
                lx = e.clientX; 
                ly = e.clientY;
                _gpuCache.lastCamera.ry = canvas._cam_ry;
                _gpuCache.lastCamera.rx = canvas._cam_rx;
                canvas._needsRedraw = true;
            }
        });
        
        canvas.addEventListener("wheel", e => { 
            if (!canvas._viewLocked) { 
                e.preventDefault(); 
                canvas._cam_zoom = Math.min(Math.max(canvas._cam_zoom + e.deltaY * 0.005, 1.5), 10); 
                _gpuCache.lastCamera.zoom = canvas._cam_zoom;
                canvas._needsRedraw = true;
            } 
        }, { passive: false });
        
        canvas._listenersAdded = true;
    }

    const mat4 = {
        lookAt: (out, eye, target, up) => {
            let [ex, ey, ez] = eye, [tx, ty, tz] = target, [ux, uy, uz] = up;
            let zx = ex - tx, zy = ey - ty, zz = ez - tz;
            let len = Math.hypot(zx, zy, zz); zx /= len; zy /= len; zz /= len;
            let xx = uy * zz - uz * zy, xy = uz * zx - ux * zz, xz = ux * zy - uy * zx;
            len = Math.hypot(xx, xy, xz);
            if (len === 0) { xx = 1; xy = 0; xz = 0; } else { xx /= len; xy /= len; xz /= len; }
            let yx = zy * xz - zz * xy, yy = zz * xx - zx * xz, yz = zx * xy - zy * xx;
            out[0] = xx; out[1] = yx; out[2] = zx; out[3] = 0;
            out[4] = xy; out[5] = yy; out[6] = zy; out[7] = 0;
            out[8] = xz; out[9] = yz; out[10] = zz; out[11] = 0;
            out[12] = -(xx * ex + xy * ey + xz * ez); out[13] = -(yx * ex + yy * ey + yz * ez); out[14] = -(zx * ex + zy * ey + zz * ez); out[15] = 1;
            return out;
        }
    };

    function draw() {
        const state = canvas._wgpuState;
        if (!state) return;

        const dpr = Math.min(window.devicePixelRatio || 1, 2);
        const w = Math.max(1, Math.round(canvas.clientWidth * dpr));
        const h = Math.max(1, Math.round(canvas.clientHeight * dpr));
        
        const sizeChanged = canvas.width !== w || canvas.height !== h || !state.msaaDepthTexture;
        if (!sizeChanged && !canvas._needsRedraw) {
            canvas._drawLoopId = requestAnimationFrame(draw);
            return;
        }
        canvas._needsRedraw = false;

        if (sizeChanged) { 
            canvas.width = w; canvas.height = h;
            if (state.msaaDepthTexture) state.msaaDepthTexture.destroy();
            state.msaaDepthTexture = device.createTexture({ size: [w, h], format: 'depth32float', sampleCount: 4, usage: GPUTextureUsage.RENDER_ATTACHMENT | GPUTextureUsage.TEXTURE_BINDING });
            if (state.msaaColorTexture) state.msaaColorTexture.destroy();
            state.msaaColorTexture = device.createTexture({ size: [w, h], format: presentationFormat, sampleCount: 4, usage: GPUTextureUsage.RENDER_ATTACHMENT });
            if (state.resolvedColorTexture) state.resolvedColorTexture.destroy();
            state.resolvedColorTexture = device.createTexture({ size: [w, h], format: presentationFormat, sampleCount: 1, usage: GPUTextureUsage.RENDER_ATTACHMENT | GPUTextureUsage.TEXTURE_BINDING | GPUTextureUsage.COPY_SRC });
            state.postBindGroup = device.createBindGroup({
                layout: state.postBindGroupLayout,
                entries: [
                    { binding: 0, resource: state.resolvedColorTexture.createView() },
                    { binding: 1, resource: state.msaaDepthTexture.createView() },
                    { binding: 2, resource: state.linearSampler },
                ]
            });
        }

        const aspect = w / h;
        const proj = new Float32Array(16);
        const f = 1.0 / Math.tan(Math.PI / 8.0);
        proj[0] = f / aspect;
        proj[5] = f;
        proj[10] = (100.0 + 0.1) / (0.1 - 100.0);
        proj[11] = -1.0;
        proj[14] = (2.0 * 100.0 * 0.1) / (0.1 - 100.0);
        proj[15] = 0;
        const camX = canvas._cam_zoom * Math.cos(canvas._cam_ry) * Math.cos(canvas._cam_rx);
        const camY = canvas._cam_zoom * Math.sin(canvas._cam_ry) * Math.cos(canvas._cam_rx);
        const camZ = canvas._cam_zoom * Math.sin(canvas._cam_rx);
        const view = new Float32Array(16);
        mat4.lookAt(view, [camX, camY, camZ], [0, 0, 0], [0, 0, 1]);

        device.queue.writeBuffer(state.uniformBuffer, 0, proj);
        device.queue.writeBuffer(state.uniformBuffer, 64, view);

        const commandEncoder = device.createCommandEncoder();
        const passEncoder = commandEncoder.beginRenderPass({
            colorAttachments: [{ view: state.msaaColorTexture.createView(), resolveTarget: state.resolvedColorTexture.createView(), clearValue: { r: 1, g: 1, b: 1, a: 1 }, loadOp: 'clear', storeOp: 'discard' }],
            // depthStoreOp must stay 'store' because postBindGroup binding 1 samples msaaDepthTexture.
            depthStencilAttachment: { view: state.msaaDepthTexture.createView(), depthClearValue: 1, depthLoadOp: 'clear', depthStoreOp: 'store' },
        });
        if (state.faceBundle) {
            passEncoder.executeBundles([state.faceBundle]);
        }
        passEncoder.end();

        const postEncoder = commandEncoder.beginRenderPass({
            colorAttachments: [{ view: context.getCurrentTexture().createView(), clearValue: { r: 1, g: 1, b: 1, a: 1 }, loadOp: 'clear', storeOp: 'store' }]
        });
        postEncoder.setPipeline(state.postPipeline);
        postEncoder.setBindGroup(0, state.postBindGroup);
        postEncoder.draw(3);
        postEncoder.end();

        device.queue.submit([commandEncoder.finish()]);
        canvas._drawLoopId = requestAnimationFrame(draw);
    }
    draw();

    } catch (err) {
        console.error("WebGPU Init Error:", err);
    } finally {
        canvas._isInitializing = false;
    }
};

window.initWebGPUDodecaMesh = async (canvasId, facePosArr, faceColArr, viewLocked, renderKey) => {
    const wgslShaders = window._gpuShaders?.render;
    const postProcessWgsl = window._gpuShaders?.post;
    if (!wgslShaders || !postProcessWgsl) return;

    const canvas = document.getElementById(canvasId);
    if (!canvas || canvas._isInitializing) return;
    canvas._isInitializing = true;

    try {
        if (canvas._drawLoopId) cancelAnimationFrame(canvas._drawLoopId);
        window.disposeWebGPU(canvasId);
        if (!navigator.gpu) return;

        if (!_gpuCache.device) {
            _gpuCache.adapter = await navigator.gpu.requestAdapter();
            if (!_gpuCache.adapter) throw new Error("No GPU adapter found");
            _gpuCache.device = await _gpuCache.adapter.requestDevice();
        }
        const device = _gpuCache.device;
        const context = canvas.getContext('webgpu');
        const presentationFormat = navigator.gpu.getPreferredCanvasFormat();
        canvas.width = canvas.clientWidth || 600;
        canvas.height = canvas.clientHeight || 400;
        canvas.style.touchAction = 'none';
        context.configure({ device, format: presentationFormat, alphaMode: 'opaque' });
        canvas._viewLocked = !!viewLocked;
        canvas._renderKey = renderKey;

        const facePos = new Float32Array(facePosArr);
        const faceCol = new Float32Array(faceColArr);
        const totalFaceVertices = Math.floor(facePos.length / 3);
        const facePosBuffer = device.createBuffer({ size: Math.max(16, facePos.byteLength), usage: GPUBufferUsage.VERTEX | GPUBufferUsage.COPY_DST });
        const faceColBuffer = device.createBuffer({ size: Math.max(16, faceCol.byteLength), usage: GPUBufferUsage.VERTEX | GPUBufferUsage.COPY_DST });
        device.queue.writeBuffer(facePosBuffer, 0, facePos);
        device.queue.writeBuffer(faceColBuffer, 0, faceCol);

        const shaderModule = device.createShaderModule({ code: wgslShaders });
        const bindGroupLayout = device.createBindGroupLayout({
            entries: [{ binding: 0, visibility: GPUShaderStage.VERTEX, buffer: { type: "uniform" } }]
        });
        const vertexBuffers = [
            { arrayStride: 12, attributes: [{ shaderLocation: 0, offset: 0, format: 'float32x3' }] },
            { arrayStride: 16, attributes: [{ shaderLocation: 1, offset: 0, format: 'float32x4' }] }
        ];
        const blend = {
            color: { srcFactor: 'src-alpha', dstFactor: 'one-minus-src-alpha', operation: 'add' },
            alpha: { srcFactor: 'one', dstFactor: 'one-minus-src-alpha', operation: 'add' },
        };
        const facePipeline = device.createRenderPipeline({
            layout: device.createPipelineLayout({ bindGroupLayouts: [bindGroupLayout] }),
            vertex: { module: shaderModule, entryPoint: 'vs_main', buffers: vertexBuffers },
            fragment: { module: shaderModule, entryPoint: 'fs_main', targets: [{ format: presentationFormat, blend }] },
            primitive: { topology: 'triangle-list' },
            depthStencil: { depthWriteEnabled: true, depthCompare: 'less', format: 'depth32float', depthBias: 2, depthBiasSlopeScale: 2.0 },
            multisample: { count: 4 },
        });

        const postModule = device.createShaderModule({ code: postProcessWgsl });
        const postBindGroupLayout = device.createBindGroupLayout({
            entries: [
                { binding: 0, visibility: GPUShaderStage.FRAGMENT, texture: { sampleType: 'float', viewDimension: '2d' } },
                { binding: 1, visibility: GPUShaderStage.FRAGMENT, texture: { sampleType: 'depth', viewDimension: '2d', multisampled: true } },
                { binding: 2, visibility: GPUShaderStage.FRAGMENT, sampler: { type: 'filtering' } },
            ]
        });
        const postPipeline = device.createRenderPipeline({
            layout: device.createPipelineLayout({ bindGroupLayouts: [postBindGroupLayout] }),
            vertex: { module: postModule, entryPoint: 'vs_post' },
            fragment: { module: postModule, entryPoint: 'fs_post', targets: [{ format: presentationFormat }] },
            primitive: { topology: 'triangle-list' }
        });
        const linearSampler = device.createSampler({ magFilter: 'linear', minFilter: 'linear' });

        const uniformBuffer = device.createBuffer({ size: 128, usage: GPUBufferUsage.UNIFORM | GPUBufferUsage.COPY_DST });
        const bindGroup = device.createBindGroup({
            layout: bindGroupLayout,
            entries: [{ binding: 0, resource: { buffer: uniformBuffer } }]
        });

        let faceBundle = null;
        if (totalFaceVertices > 0) {
            const be = device.createRenderBundleEncoder({ colorFormats: [presentationFormat], depthStencilFormat: 'depth32float', sampleCount: 4 });
            be.setBindGroup(0, bindGroup);
            be.setPipeline(facePipeline);
            be.setVertexBuffer(0, facePosBuffer);
            be.setVertexBuffer(1, faceColBuffer);
            be.draw(totalFaceVertices);
            faceBundle = be.finish();
        }

        canvas._wgpuState = {
            device, context, presentationFormat,
            facePosBuffer, faceColBuffer, uniformBuffer,
            facePipeline, bindGroup, faceBundle,
            postPipeline, postBindGroupLayout, linearSampler,
            totalFaceVertices, lastW: 0, lastH: 0
        };
        canvas._needsRedraw = true;
        canvas._cam_ry = _gpuCache.lastCamera.ry;
        canvas._cam_rx = _gpuCache.lastCamera.rx;
        canvas._cam_zoom = _gpuCache.lastCamera.zoom;

        if (!canvas._listenersAdded) {
            let dragging = false, lx = 0, ly = 0;
            canvas.addEventListener("pointerdown", e => { if (canvas._viewLocked) return; dragging = true; lx = e.clientX; ly = e.clientY; canvas.setPointerCapture(e.pointerId); });
            canvas.addEventListener("pointerup", e => { dragging = false; canvas.releasePointerCapture(e.pointerId); });
            canvas.addEventListener("pointercancel", e => { dragging = false; canvas.releasePointerCapture(e.pointerId); });
            canvas.addEventListener("pointermove", e => {
                if (canvas._viewLocked || !dragging) return;
                canvas._cam_ry -= (e.clientX - lx) * 0.01;
                canvas._cam_rx = Math.min(Math.max(canvas._cam_rx + (e.clientY - ly) * 0.01, 0.01), Math.PI / 2 - 0.01);
                lx = e.clientX; ly = e.clientY;
                _gpuCache.lastCamera.ry = canvas._cam_ry;
                _gpuCache.lastCamera.rx = canvas._cam_rx;
                canvas._needsRedraw = true;
            });
            canvas.addEventListener("wheel", e => {
                if (canvas._viewLocked) return;
                e.preventDefault();
                canvas._cam_zoom = Math.min(Math.max(canvas._cam_zoom + e.deltaY * 0.005, 1.5), 10);
                _gpuCache.lastCamera.zoom = canvas._cam_zoom;
                canvas._needsRedraw = true;
            }, { passive: false });
            canvas._listenersAdded = true;
        }

        const lookAt = (out, eye, target, up) => {
            let [ex, ey, ez] = eye, [tx, ty, tz] = target, [ux, uy, uz] = up;
            let zx = ex - tx, zy = ey - ty, zz = ez - tz;
            let l = Math.hypot(zx, zy, zz) || 1; zx /= l; zy /= l; zz /= l;
            let xx = uy * zz - uz * zy, xy = uz * zx - ux * zz, xz = ux * zy - uy * zx;
            l = Math.hypot(xx, xy, xz);
            if (l === 0) { xx = 1; xy = 0; xz = 0; } else { xx /= l; xy /= l; xz /= l; }
            let yx = zy * xz - zz * xy, yy = zz * xx - zx * xz, yz = zx * xy - zy * xx;
            out[0] = xx; out[1] = yx; out[2] = zx; out[3] = 0;
            out[4] = xy; out[5] = yy; out[6] = zy; out[7] = 0;
            out[8] = xz; out[9] = yz; out[10] = zz; out[11] = 0;
            out[12] = -(xx*ex+xy*ey+xz*ez); out[13] = -(yx*ex+yy*ey+yz*ez); out[14] = -(zx*ex+zy*ey+zz*ez); out[15] = 1;
        };

        function draw() {
            const st = canvas._wgpuState;
            if (!st) return;
            const dpr = Math.min(window.devicePixelRatio || 1, 2);
            const w = Math.max(1, Math.round(canvas.clientWidth * dpr));
            const h = Math.max(1, Math.round(canvas.clientHeight * dpr));
            const sizeChanged = canvas.width !== w || canvas.height !== h || !st.msaaDepthTexture;
            if (!sizeChanged && !canvas._needsRedraw) { canvas._drawLoopId = requestAnimationFrame(draw); return; }
            canvas._needsRedraw = false;
            if (sizeChanged) {
                canvas.width = w; canvas.height = h;
                if (st.msaaDepthTexture) st.msaaDepthTexture.destroy();
                if (st.msaaColorTexture) st.msaaColorTexture.destroy();
                if (st.resolvedColorTexture) st.resolvedColorTexture.destroy();
                st.msaaDepthTexture = device.createTexture({ size: [w, h], format: 'depth32float', sampleCount: 4, usage: GPUTextureUsage.RENDER_ATTACHMENT | GPUTextureUsage.TEXTURE_BINDING });
                st.msaaColorTexture = device.createTexture({ size: [w, h], format: presentationFormat, sampleCount: 4, usage: GPUTextureUsage.RENDER_ATTACHMENT });
                st.resolvedColorTexture = device.createTexture({ size: [w, h], format: presentationFormat, sampleCount: 1, usage: GPUTextureUsage.RENDER_ATTACHMENT | GPUTextureUsage.TEXTURE_BINDING | GPUTextureUsage.COPY_SRC });
                st.postBindGroup = device.createBindGroup({
                    layout: st.postBindGroupLayout,
                    entries: [
                        { binding: 0, resource: st.resolvedColorTexture.createView() },
                        { binding: 1, resource: st.msaaDepthTexture.createView() },
                        { binding: 2, resource: st.linearSampler },
                    ]
                });
            }
            const proj = new Float32Array(16);
            const f = 1.0 / Math.tan(Math.PI / 8.0);
            proj[0] = f / (w / h); proj[5] = f;
            proj[10] = (100.0 + 0.1) / (0.1 - 100.0); proj[11] = -1.0;
            proj[14] = (2.0 * 100.0 * 0.1) / (0.1 - 100.0); proj[15] = 0;
            const cx = canvas._cam_zoom * Math.cos(canvas._cam_ry) * Math.cos(canvas._cam_rx);
            const cy = canvas._cam_zoom * Math.sin(canvas._cam_ry) * Math.cos(canvas._cam_rx);
            const cz = canvas._cam_zoom * Math.sin(canvas._cam_rx);
            const view = new Float32Array(16);
            lookAt(view, [cx, cy, cz], [0, 0, 0], [0, 0, 1]);
            device.queue.writeBuffer(st.uniformBuffer, 0, proj);
            device.queue.writeBuffer(st.uniformBuffer, 64, view);

            const enc = device.createCommandEncoder();
            const rp = enc.beginRenderPass({
                colorAttachments: [{ view: st.msaaColorTexture.createView(), resolveTarget: st.resolvedColorTexture.createView(), clearValue: { r: 1, g: 1, b: 1, a: 1 }, loadOp: 'clear', storeOp: 'discard' }],
                depthStencilAttachment: { view: st.msaaDepthTexture.createView(), depthClearValue: 1, depthLoadOp: 'clear', depthStoreOp: 'store' },
            });
            if (st.faceBundle) rp.executeBundles([st.faceBundle]);
            rp.end();
            const post = enc.beginRenderPass({
                colorAttachments: [{ view: context.getCurrentTexture().createView(), clearValue: { r: 1, g: 1, b: 1, a: 1 }, loadOp: 'clear', storeOp: 'store' }]
            });
            post.setPipeline(st.postPipeline);
            post.setBindGroup(0, st.postBindGroup);
            post.draw(3);
            post.end();
            device.queue.submit([enc.finish()]);
            canvas._drawLoopId = requestAnimationFrame(draw);
        }
        draw();
    } catch (err) {
        console.error("WebGPU Dodeca Init Error:", err);
    } finally {
        canvas._isInitializing = false;
    }
};

window.captureCanvasWebGPU = async (canvasId) => {
    console.log("[Hywe Debug] captureCanvasWebGPU called for canvasId:", canvasId);
    const canvas = document.getElementById(canvasId);
    const state = canvas?._wgpuState;
    if (!state) {
        console.warn("[Hywe Debug] captureCanvasWebGPU: canvas or _wgpuState is missing!", { canvas, state });
        return null;
    }
    const { device, resolvedColorTexture } = state;
    const w = canvas.width, h = canvas.height;
    const bytesPerRow = Math.ceil((w * 4) / 256) * 256;
    const readBuffer = device.createBuffer({ size: bytesPerRow * h, usage: GPUBufferUsage.COPY_DST | GPUBufferUsage.MAP_READ });
    const encoder = device.createCommandEncoder();
    encoder.copyTextureToBuffer({ texture: resolvedColorTexture }, { buffer: readBuffer, bytesPerRow }, [w, h]);
    device.queue.submit([encoder.finish()]);
    await readBuffer.mapAsync(GPUMapMode.READ);
    const data = new Uint8ClampedArray(readBuffer.getMappedRange());
    const tempCanvas = document.createElement('canvas');
    tempCanvas.width = w; tempCanvas.height = h;
    const ctx = tempCanvas.getContext('2d'), imageData = ctx.createImageData(w, h);
    
    let minX = w, minY = h, maxX = -1, maxY = -1;
    const isBGRA = state.presentationFormat === 'bgra8unorm';
    for (let y = 0; y < h; y++) {
        const srcOffset = y * bytesPerRow;
        const dstOffset = y * w * 4;
        for (let x = 0; x < w; x++) {
            const srcIdx = srcOffset + x * 4;
            const dstIdx = dstOffset + x * 4;
            let r, g, b, a;
            if (isBGRA) {
                r = data[srcIdx + 2];     // R
                g = data[srcIdx + 1];     // G
                b = data[srcIdx];         // B
                a = data[srcIdx + 3];     // A
            } else {
                r = data[srcIdx];
                g = data[srcIdx + 1];
                b = data[srcIdx + 2];
                a = data[srcIdx + 3];
            }
            imageData.data[dstIdx] = r;
            imageData.data[dstIdx + 1] = g;
            imageData.data[dstIdx + 2] = b;
            imageData.data[dstIdx + 3] = a;

            // Detect non-white content pixels
            if ((r < 250 || g < 250 || b < 250) && a > 10) {
                if (x < minX) minX = x;
                if (x > maxX) maxX = x;
                if (y < minY) minY = y;
                if (y > maxY) maxY = y;
            }
        }
    }
    
    ctx.putImageData(imageData, 0, 0);

    let dataUrl;
    if (maxX >= minX && maxY >= minY) {
        const modelW = maxX - minX + 1;
        const modelH = maxY - minY + 1;
        const pad = Math.round(Math.max(28, Math.min(modelW, modelH) * 0.05));
        const cropX = Math.max(0, minX - pad);
        const cropY = Math.max(0, minY - pad);
        const cropMaxX = Math.min(w - 1, maxX + pad);
        const cropMaxY = Math.min(h - 1, maxY + pad);
        const cropW = cropMaxX - cropX + 1;
        const cropH = cropMaxY - cropY + 1;

        const croppedCanvas = document.createElement('canvas');
        croppedCanvas.width = cropW;
        croppedCanvas.height = cropH;
        const cropCtx = croppedCanvas.getContext('2d');
        cropCtx.fillStyle = '#ffffff';
        cropCtx.fillRect(0, 0, cropW, cropH);
        cropCtx.drawImage(tempCanvas, cropX, cropY, cropW, cropH, 0, 0, cropW, cropH);
        dataUrl = croppedCanvas.toDataURL('image/png');
    } else {
        dataUrl = tempCanvas.toDataURL('image/png');
    }

    readBuffer.unmap(); readBuffer.destroy();
    return dataUrl;
};
window.captureCanvasSVG = window.captureCanvasWebGPU;
window.export3DToSVG = (canvasId, filename) => {
    window.captureCanvasWebGPU(canvasId).then(d => {
        if (d) {
            const pngName = filename.replace(/\.svg$/i, ".png");
            if (window.triggerDirectDownload) {
                window.triggerDirectDownload(d, pngName);
            } else {
                const a = document.createElement("a");
                a.href = d;
                a.download = pngName;
                document.body.appendChild(a);
                a.click();
                setTimeout(() => a.remove(), 1000);
            }
        }
    });
};

const http = require("http");

const READY_STATUS_CODES = new Set([200, 301, 302, 303, 307, 308]);

function healthCheckUrl(baseUrl) {
  return new URL("/healthz.txt", baseUrl).toString();
}

function recentOutputMessage(lines) {
  const recent = (lines || []).filter(Boolean).slice(-12);
  if (!recent.length) return "";
  return ` Recent R output: ${recent.join(" | ")}`;
}

function waitForHttp(url, options = {}) {
  const normalized = typeof options === "number" ? { timeoutMs: options } : (options || {});
  const timeoutMs = Number.isFinite(Number(normalized.timeoutMs)) && Number(normalized.timeoutMs) > 0
    ? Number(normalized.timeoutMs)
    : 120000;
  const requestTimeoutMs = Number.isFinite(Number(normalized.requestTimeoutMs)) && Number(normalized.requestTimeoutMs) > 0
    ? Number(normalized.requestTimeoutMs)
    : 10000;
  const retryIntervalMs = Number.isFinite(Number(normalized.retryIntervalMs)) && Number(normalized.retryIntervalMs) >= 0
    ? Number(normalized.retryIntervalMs)
    : 500;
  const fallbackUrl = normalized.fallbackUrl || "";
  const signal = normalized.signal || null;
  const httpGet = normalized.httpGet || http.get;
  const onRetry = typeof normalized.onRetry === "function" ? normalized.onRetry : null;
  const started = Date.now();

  return new Promise((resolve, reject) => {
    let settled = false;
    let activeReq = null;
    let retryTimer = null;
    let probeUrl = url;

    const cleanup = () => {
      if (retryTimer) {
        clearTimeout(retryTimer);
        retryTimer = null;
      }
      if (activeReq) {
        const reqToDestroy = activeReq;
        activeReq = null;
        try {
          reqToDestroy.destroy();
        } catch (_) {}
      }
      if (signal) {
        signal.removeEventListener("abort", onAbort);
      }
    };

    const finish = (callback, value) => {
      if (settled) return;
      settled = true;
      cleanup();
      callback(value);
    };

    const onAbort = () => {
      const error = new Error(`Aborted waiting for ${url}`);
      error.code = "ABORT_ERR";
      finish(reject, error);
    };

    if (signal) {
      if (signal.aborted) {
        onAbort();
        return;
      }
      signal.addEventListener("abort", onAbort, { once: true });
    }

    const scheduleRetry = (reason) => {
      if (settled) return;
      const elapsedMs = Date.now() - started;
      if (onRetry) {
        try {
          onRetry({ url: probeUrl, reason, elapsedMs });
        } catch (_) {}
      }
      const remainingMs = timeoutMs - elapsedMs;
      if (remainingMs <= 0) {
        finish(reject, new Error(`Timed out waiting for ${url}`));
        return;
      }
      retryTimer = setTimeout(() => {
        retryTimer = null;
        tick();
      }, Math.min(retryIntervalMs, remainingMs));
    };

    const tick = () => {
      if (settled) return;
      const remainingMs = timeoutMs - (Date.now() - started);
      if (remainingMs <= 0) {
        finish(reject, new Error(`Timed out waiting for ${url}`));
        return;
      }

      let attemptDone = false;
      let req = null;
      const completeAttempt = (reason) => {
        if (settled || attemptDone) return;
        attemptDone = true;
        if (activeReq === req) activeReq = null;
        scheduleRetry(reason);
      };

      try {
        req = httpGet(probeUrl, { agent: false }, (res) => {
          if (typeof res?.resume === "function") res.resume();
          if (settled || attemptDone) return;
          if (READY_STATUS_CODES.has(res?.statusCode)) {
            attemptDone = true;
            if (activeReq === req) activeReq = null;
            finish(resolve, probeUrl);
            return;
          }
          if (res?.statusCode === 404 && fallbackUrl && probeUrl !== fallbackUrl) {
            probeUrl = fallbackUrl;
            completeAttempt("http-404-fallback");
            return;
          }
          completeAttempt(`http-${res?.statusCode ?? "unknown"}`);
        });
      } catch (error) {
        completeAttempt(error?.code || error?.message || "request-throw");
        return;
      }

      activeReq = req;
      req.on("error", (error) => {
        completeAttempt(error?.code || error?.message || "request-error");
      });
      req.setTimeout(Math.min(requestTimeoutMs, remainingMs), () => {
        if (settled || attemptDone) return;
        // Mark the attempt done BEFORE destroying the request so the
        // ECONNRESET emitted by req.destroy() cannot schedule a duplicate retry.
        attemptDone = true;
        if (activeReq === req) activeReq = null;
        try {
          req.destroy();
        } catch (_) {}
        scheduleRetry("request-timeout");
      });
    };

    tick();
  });
}

function waitForShinyReady(url, childProcess, getRecentOutput, options = {}) {
  const normalized = typeof options === "number" ? { timeoutMs: options } : (options || {});
  const probeUrl = normalized.probeUrl || healthCheckUrl(url);
  const controller = new AbortController();

  return new Promise((resolve, reject) => {
    let settled = false;

    const onExit = (code, signal) => {
      const detail = recentOutputMessage(getRecentOutput());
      finish(
        reject,
        new Error(`R/Shiny stopped before CGeV was ready (${code ?? signal}).${detail}`)
      );
    };

    const onError = (error) => {
      finish(reject, new Error(`Unable to start R/Shiny: ${error.message}`));
    };

    const finish = (callback, value) => {
      if (settled) return;
      settled = true;
      if (typeof childProcess?.off === "function") {
        childProcess.off("exit", onExit);
        childProcess.off("error", onError);
      } else if (typeof childProcess?.removeListener === "function") {
        childProcess.removeListener("exit", onExit);
        childProcess.removeListener("error", onError);
      }
      controller.abort();
      callback(value);
    };

    childProcess.once("exit", onExit);
    childProcess.once("error", onError);

    waitForHttp(probeUrl, {
      ...normalized,
      fallbackUrl: normalized.fallbackUrl !== undefined ? normalized.fallbackUrl : url,
      signal: controller.signal
    }).then(
      (resolvedUrl) => finish(resolve, resolvedUrl),
      (error) => {
        if (settled) return;
        const detail = recentOutputMessage(getRecentOutput());
        finish(reject, new Error(`${error.message}.${detail}`));
      }
    );
  });
}

module.exports = {
  healthCheckUrl,
  recentOutputMessage,
  waitForHttp,
  waitForShinyReady
};

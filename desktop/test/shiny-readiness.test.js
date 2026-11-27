const assert = require("node:assert/strict");
const { EventEmitter } = require("node:events");
const test = require("node:test");
const {
  healthCheckUrl,
  waitForHttp,
  waitForShinyReady
} = require("../src/shiny-readiness");

function makeFakeRequest(behavior) {
  const req = new EventEmitter();
  let timeoutId = null;
  req.destroyed = false;
  req.setTimeout = (ms, cb) => {
    timeoutId = setTimeout(() => {
      if (!req.destroyed) cb();
    }, ms);
    return req;
  };
  req.destroy = () => {
    if (req.destroyed) return req;
    req.destroyed = true;
    if (timeoutId) {
      clearTimeout(timeoutId);
      timeoutId = null;
    }
    // Mirror Node.js http.ClientRequest: destroying an in-flight request
    // emits ECONNRESET on the error listener.
    process.nextTick(() => {
      const error = new Error("socket hang up");
      error.code = "ECONNRESET";
      req.emit("error", error);
    });
    return req;
  };
  req._clearTimer = () => {
    if (timeoutId) {
      clearTimeout(timeoutId);
      timeoutId = null;
    }
  };
  behavior(req);
  return req;
}

test("waitForShinyReady probes /healthz.txt instead of root /", async () => {
  const seenUrls = [];
  const child = new EventEmitter();
  const fakeHttpGet = (url, _options, onResponse) => {
    seenUrls.push(url);
    return makeFakeRequest((req) => {
      process.nextTick(() => {
        if (req.destroyed) return;
        req._clearTimer();
        onResponse({ statusCode: 200, resume() {} });
      });
    });
  };

  assert.equal(healthCheckUrl("http://127.0.0.1:42451"), "http://127.0.0.1:42451/healthz.txt");
  const resolved = await waitForShinyReady(
    "http://127.0.0.1:42451",
    child,
    () => ["Listening on http://127.0.0.1:42451"],
    { httpGet: fakeHttpGet, retryIntervalMs: 10, requestTimeoutMs: 200, timeoutMs: 1000 }
  );
  assert.equal(resolved, "http://127.0.0.1:42451/healthz.txt");
  assert.deepEqual(seenUrls, ["http://127.0.0.1:42451/healthz.txt"]);
  assert.equal(child.listenerCount("exit"), 0);
  assert.equal(child.listenerCount("error"), 0);
});

test("request timeout never causes duplicate retries or concurrent request storms", async () => {
  let activeCount = 0;
  let maxConcurrent = 0;
  let attempts = 0;
  const retryReasons = [];

  const fakeHttpGet = (_url, _options, onResponse) => {
    attempts += 1;
    activeCount += 1;
    maxConcurrent = Math.max(maxConcurrent, activeCount);
    const attemptNumber = attempts;

    return makeFakeRequest((req) => {
      const release = () => {
        activeCount = Math.max(0, activeCount - 1);
      };
      req.once("error", release);

      if (attemptNumber <= 2) {
        // Stall longer than requestTimeoutMs so req.setTimeout + req.destroy() fires twice.
        const slow = setTimeout(() => {
          if (req.destroyed) return;
          req._clearTimer();
          release();
          onResponse({ statusCode: 200, resume() {} });
        }, 500);
        req.once("error", () => clearTimeout(slow));
      } else {
        setTimeout(() => {
          if (req.destroyed) return;
          req._clearTimer();
          release();
          onResponse({ statusCode: 200, resume() {} });
        }, 10);
      }
    });
  };

  await waitForHttp("http://127.0.0.1:42451/healthz.txt", {
    httpGet: fakeHttpGet,
    requestTimeoutMs: 35,
    retryIntervalMs: 20,
    timeoutMs: 2000,
    onRetry: ({ reason }) => retryReasons.push(reason)
  });

  // Wait briefly to guarantee no stray duplicate timers fire after resolution.
  await new Promise((resolve) => setTimeout(resolve, 120));

  assert.equal(attempts, 3, "must issue strictly one retry per timed-out request");
  assert.equal(maxConcurrent, 1, "must never overlap polling requests");
  assert.deepEqual(retryReasons, ["request-timeout", "request-timeout"]);
});

test("waitForShinyReady falls back to root / when /healthz.txt returns 404", async () => {
  const seenUrls = [];
  const child = new EventEmitter();
  const fakeHttpGet = (url, _options, onResponse) => {
    seenUrls.push(url);
    return makeFakeRequest((req) => {
      process.nextTick(() => {
        if (req.destroyed) return;
        req._clearTimer();
        const statusCode = url.endsWith("/healthz.txt") ? 404 : 200;
        onResponse({ statusCode, resume() {} });
      });
    });
  };

  const resolved = await waitForShinyReady(
    "http://127.0.0.1:42451",
    child,
    () => [],
    { httpGet: fakeHttpGet, retryIntervalMs: 5, requestTimeoutMs: 200, timeoutMs: 1000 }
  );
  assert.equal(resolved, "http://127.0.0.1:42451");
  assert.deepEqual(seenUrls, [
    "http://127.0.0.1:42451/healthz.txt",
    "http://127.0.0.1:42451"
  ]);
});

test("waitForShinyReady aborts pending HTTP probes immediately when R exits early", async () => {
  let attempts = 0;
  let destroyedRequests = 0;
  const child = new EventEmitter();

  const fakeHttpGet = () => {
    attempts += 1;
    return makeFakeRequest((req) => {
      const originalDestroy = req.destroy.bind(req);
      req.destroy = () => {
        destroyedRequests += 1;
        return originalDestroy();
      };
    });
  };

  const promise = waitForShinyReady(
    "http://127.0.0.1:42451",
    child,
    () => ["Error in library(shiny)"],
    { httpGet: fakeHttpGet, retryIntervalMs: 15, requestTimeoutMs: 500, timeoutMs: 5000 }
  );

  setTimeout(() => child.emit("exit", 1, null), 25);

  await assert.rejects(
    promise,
    /R\/Shiny stopped before CGeV was ready \(1\)\. Recent R output: Error in library\(shiny\)/
  );

  const attemptsAtExit = attempts;
  await new Promise((resolve) => setTimeout(resolve, 100));
  assert.equal(attempts, attemptsAtExit, "no further probes may run after child process exits");
  assert.ok(destroyedRequests >= 1, "active request must be destroyed on early exit");
});

test("waitForShinyReady reports recent R output on timeout and stops polling", async () => {
  let attempts = 0;
  const child = new EventEmitter();
  const fakeHttpGet = () => {
    attempts += 1;
    return makeFakeRequest((req) => {
      process.nextTick(() => {
        const error = new Error("connect ECONNREFUSED 127.0.0.1:42451");
        error.code = "ECONNREFUSED";
        req._clearTimer();
        req.emit("error", error);
      });
    });
  };

  await assert.rejects(
    waitForShinyReady(
      "http://127.0.0.1:42451",
      child,
      () => ["Listening on http://127.0.0.1:42451"],
      { httpGet: fakeHttpGet, retryIntervalMs: 15, requestTimeoutMs: 50, timeoutMs: 80 }
    ),
    /Timed out waiting for http:\/\/127\.0\.0\.1:42451\/healthz\.txt\. Recent R output: Listening on http:\/\/127\.0\.0\.1:42451/
  );

  const attemptsAtTimeout = attempts;
  await new Promise((resolve) => setTimeout(resolve, 100));
  assert.equal(attempts, attemptsAtTimeout, "no probes may continue after timeout");
});

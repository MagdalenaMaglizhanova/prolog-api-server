```js
const express = require("express");
const cors = require("cors");
const { spawn } = require("child_process");
const fs = require("fs");
const path = require("path");
const { createClient } = require("@supabase/supabase-js");
const ws = require("ws");
const crypto = require("crypto");

const app = express();
const port = process.env.PORT || 10001;

app.use(cors());
app.use(express.json({ limit: "50mb" }));

// ===============================
// Supabase client
// ===============================

if (!process.env.SUPABASE_URL || !process.env.SUPABASE_SECRET_KEY) {
  throw new Error("Missing Supabase environment variables");
}

const supabase = createClient(
  process.env.SUPABASE_URL,
  process.env.SUPABASE_SECRET_KEY,
  {
    realtime: {
      transport: ws
    }
  }
);

console.log("[INIT] Supabase client initialized");

// ===============================
// Runtime directories
// ===============================

const RUNTIME_ROOT = path.join(__dirname, "runtime");

fs.mkdirSync(RUNTIME_ROOT, { recursive: true });

console.log(`[INIT] Runtime directory: ${RUNTIME_ROOT}`);

// ===============================
// User sessions
// ===============================

const userSessions = new Map();

const DEFAULT_TIMEOUT = 30000;
const SESSION_INIT_TIMEOUT = 10000;
const CLEANUP_INTERVAL = 10 * 60 * 1000;
const SESSION_MAX_AGE = 30 * 60 * 1000;

function sleep(ms) {
  return new Promise(resolve => setTimeout(resolve, ms));
}

function isProcessAlive(session) {
  return Boolean(
    session &&
    session.prolog &&
    !session.prolog.killed &&
    session.processExited !== true
  );
}

// ===============================
// Prolog process creation
// ===============================

function createPrologProcess(userId) {
  console.log(`[PROLOG][${userId}] Creating new Prolog process`);

  const prolog = spawn(
    "swipl",
    [
      "-q",
      "-s",
      path.join(__dirname, "prolog", "main.pl"),
      "-g",
      "notrace"
    ],
    {
      env: {
        ...process.env,
        LANG: "en_US.UTF-8",
        LC_ALL: "en_US.UTF-8"
      },
      stdio: ["pipe", "pipe", "pipe"]
    }
  );

  const session = {
    userId,
    prolog,

    stdoutBuffer: "",
    stderrBuffer: "",

    domain: null,
    lastUsed: Date.now(),

    queue: Promise.resolve(),

    processExited: false,
    initialized: false,
    closing: false,

    commandCounter: 0
  };

  prolog.stdout.setEncoding("utf8");
  prolog.stderr.setEncoding("utf8");

  prolog.stdout.on("data", chunk => {
    session.stdoutBuffer += chunk;

    // Prevent unlimited memory growth.
    if (session.stdoutBuffer.length > 2_000_000) {
      session.stdoutBuffer =
        session.stdoutBuffer.slice(-1_000_000);
    }

    console.log(
      `[PROLOG STDOUT][${userId}] ${chunk.trim()}`
    );
  });

  prolog.stderr.on("data", chunk => {
    session.stderrBuffer += chunk;

    if (session.stderrBuffer.length > 500_000) {
      session.stderrBuffer =
        session.stderrBuffer.slice(-250_000);
    }

    console.error(
      `[PROLOG STDERR][${userId}] ${chunk.trim()}`
    );
  });

  prolog.on("error", err => {
    console.error(
      `[PROLOG][${userId}] Process error:`,
      err
    );

    session.processExited = true;
  });

  prolog.on("exit", (code, signal) => {
    console.log(
      `[PROLOG][${userId}] Process exited. Code: ${code}, signal: ${signal}`
    );

    session.processExited = true;

    if (userSessions.get(userId) === session) {
      userSessions.delete(userId);
    }
  });

  return session;
}

// ===============================
// Serialized Prolog execution
// ===============================

function enqueueSessionCommand(session, command, timeout = DEFAULT_TIMEOUT) {
  const operation = session.queue.then(async () => {
    if (!isProcessAlive(session)) {
      throw new Error("Prolog process is not running");
    }

    if (session.closing) {
      throw new Error("Prolog session is closing");
    }

    session.lastUsed = Date.now();

    return executePrologCommand(session, command, timeout);
  });

  // Keep the queue usable after a failed command.
  session.queue = operation.catch(() => {});

  return operation;
}

// ===============================
// Execute one Prolog command
// ===============================

function executePrologCommand(session, command, timeout) {
  return new Promise((resolve, reject) => {
    const cleanCommand = String(command)
      .trim()
      .replace(/\.+\s*$/, "");

    if (!cleanCommand) {
      reject(new Error("Empty Prolog command"));
      return;
    }

    if (!isProcessAlive(session)) {
      reject(new Error("Prolog process is not available"));
      return;
    }

    const commandId = [
      "PROLOG_END",
      session.commandCounter++,
      crypto.randomBytes(6).toString("hex")
    ].join("_");

    const successMarker = `${commandId}_success`;
    const failureMarker = `${commandId}_failure`;
    const errorMarker = `${commandId}_error`;

    const startIndex = session.stdoutBuffer.length;

    const start = Date.now();

    let settled = false;
    let timer;

    console.log(
      `[PROLOG][${session.userId}] Sending command: "${cleanCommand}"`
    );

    function cleanup() {
      if (timer) {
        clearTimeout(timer);
      }

      session.prolog.stdout.removeListener("data", onData);
      session.prolog.removeListener("exit", onExit);
    }

    function finish(error, result) {
      if (settled) return;

      settled = true;
      cleanup();

      if (error) {
        reject(error);
      } else {
        resolve(result);
      }
    }

    function onExit() {
      finish(
        new Error("Prolog process exited during command execution")
      );
    }

    function onData() {
      const output = session.stdoutBuffer.slice(startIndex);

      let marker = null;
      let status = null;

      if (output.includes(successMarker)) {
        marker = successMarker;
        status = "success";
      } else if (output.includes(failureMarker)) {
        marker = failureMarker;
        status = "failure";
      } else if (output.includes(errorMarker)) {
        marker = errorMarker;
        status = "error";
      }

      if (!marker) return;

      const markerIndex = output.indexOf(marker);

      const result = output
        .slice(0, markerIndex)
        .trim();

      console.log(
        `[PROLOG][${session.userId}] Command completed in ${Date.now() - start}ms (${status})`
      );

      // Remove consumed output.
      session.stdoutBuffer = "";

      if (status === "failure") {
        finish(
          new Error(
            `Prolog query failed: ${cleanCommand}`
          )
        );
        return;
      }

      if (status === "error") {
        finish(
          new Error(
            `Prolog exception while executing: ${cleanCommand}\n${result}`
          )
        );
        return;
      }

      finish(null, result || "true.");
    }

    function onTimeout() {
      const partialOutput =
        session.stdoutBuffer.slice(startIndex).trim();

      console.error(
        `[PROLOG][${session.userId}] Command timeout after ${timeout}ms`
      );

      if (partialOutput) {
        console.error(
          `[PROLOG][${session.userId}] Partial output: ${partialOutput.slice(0, 300)}`
        );
      }

      finish(
        new Error(
          `Prolog timeout after ${timeout}ms. The session may be in an interactive prompt or blocked state.`
        )
      );

      // A timed-out process may be waiting for interactive input.
      // Terminate only this user's process.
      terminateSession(session, "command timeout");
    }

    session.prolog.stdout.on("data", onData);
    session.prolog.once("exit", onExit);

    timer = setTimeout(onTimeout, timeout);

    // Keep variable bindings from the user's query while forcing
    // deterministic completion and emitting a unique end marker.
    const wrappedCommand = `
      catch(
        (
          (once((${cleanCommand}))
            -> Status = success
            ;  Status = failure
          ),
          format('${commandId}_~w~n', [Status])
        ),
        Error,
        (
          print_message(error, Error),
          format('${errorMarker}~n')
        )
      ).
    `;

    session.prolog.stdin.write(
      wrappedCommand + "\n",
      "utf8",
      err => {
        if (err) {
          finish(
            new Error(`Failed to write to Prolog stdin: ${err.message}`)
          );

          terminateSession(session, "stdin write error");
        }
      }
    );
  });
}

// ===============================
// Public Prolog command function
// ===============================

async function sendToProlog(userId, command, timeout = DEFAULT_TIMEOUT) {
  let session = userSessions.get(userId);

  if (!session) {
    console.log(
      `[PROLOG][${userId}] Creating missing session`
    );

    session = createPrologProcess(userId);
    userSessions.set(userId, session);

    // Initialize through the same serialized command mechanism.
    try {
      await enqueueSessionCommand(
        session,
        `init_session('${String(userId).replace(/'/g, "''")}')`,
        SESSION_INIT_TIMEOUT
      );

      session.initialized = true;
    } catch (err) {
      terminateSession(session, "initialization failed");
      throw err;
    }
  }

  return enqueueSessionCommand(session, command, timeout);
}

// ===============================
// Session termination
// ===============================

function terminateSession(session, reason = "unknown") {
  if (!session || session.closing) return;

  session.closing = true;

  console.warn(
    `[PROLOG][${session.userId}] Terminating session: ${reason}`
  );

  if (session.prolog && !session.processExited) {
    try {
      session.prolog.kill("SIGTERM");
    } catch (err) {
      console.error(
        `[PROLOG][${session.userId}] Termination error:`,
        err.message
      );
    }

    setTimeout(() => {
      if (!session.processExited) {
        try {
          session.prolog.kill("SIGKILL");
        } catch (err) {
          // Process may already be gone.
        }
      }
    }, 2000).unref();
  }

  if (userSessions.get(session.userId) === session) {
    userSessions.delete(session.userId);
  }
}

// ===============================
// Session cleanup
// ===============================

function cleanupOldSessions() {
  const now = Date.now();

  for (const [userId, session] of userSessions.entries()) {
    if (now - session.lastUsed > SESSION_MAX_AGE) {
      console.log(
        `[CLEANUP] Removing inactive session for ${userId}`
      );

      terminateSession(session, "inactive session");
    }
  }
}

setInterval(
  cleanupOldSessions,
  CLEANUP_INTERVAL
).unref();

// ===============================
// Load domain from Supabase
// ===============================

async function loadDomain(domain) {
  console.log(`[DOMAIN] Loading domain: "${domain}"`);

  if (
    typeof domain !== "string" ||
    !/^[a-zA-Z0-9_-]+$/.test(domain)
  ) {
    throw new Error("Invalid domain name");
  }

  const domainDir = path.join(RUNTIME_ROOT, domain);

  fs.mkdirSync(domainDir, { recursive: true });

  console.log(`[DOMAIN] Target directory: ${domainDir}`);

  const { data: files, error } = await supabase
    .storage
    .from("prolog-files")
    .list(domain);

  if (error) {
    throw new Error(
      `Supabase listing error: ${error.message}`
    );
  }

  const plFiles = (files || []).filter(
    file => file.name.endsWith(".pl")
  );

  console.log(
    `[SUPABASE] Found ${plFiles.length} Prolog files`
  );

  if (plFiles.length === 0) {
    const emptyFile = path.join(
      domainDir,
      `${domain}.pl`
    );

    fs.writeFileSync(
      emptyFile,
      `% ${domain} domain\n% Add your Prolog facts here\n`,
      "utf8"
    );

    return {
      directory: domainDir,
      downloadedCount: 1,
      fileNames: [`${domain}.pl`]
    };
  }

  let downloadedCount = 0;
  const fileNames = [];

  for (const file of plFiles) {
    console.log(
      `[DOWNLOAD] Processing: ${domain}/${file.name}`
    );

    const { data, error: downloadError } = await supabase
      .storage
      .from("prolog-files")
      .download(`${domain}/${file.name}`);

    if (downloadError || !data) {
      throw new Error(
        `Failed to download ${file.name}: ${
          downloadError?.message || "No data received"
        }`
      );
    }

    const buffer = Buffer.from(
      await data.arrayBuffer()
    );

    const localPath = path.join(
      domainDir,
      file.name
    );

    fs.writeFileSync(localPath, buffer);

    downloadedCount++;
    fileNames.push(file.name);

    console.log(
      `[DOWNLOAD] Saved ${file.name} (${buffer.length} bytes)`
    );
  }

  console.log(
    `[DOMAIN] Downloaded ${downloadedCount} files`
  );

  return {
    directory: domainDir,
    downloadedCount,
    fileNames
  };
}

// ===============================
// UTF-8 output processing
// ===============================

function processPrologOutput(output) {
  if (!output) return output;

  try {
    return output
      .replace(/\\u([0-9a-fA-F]{4})/g, (_, hex) =>
        String.fromCharCode(parseInt(hex, 16))
      )
      .replace(/\\n/g, "\n")
      .replace(/\\t/g, "\t");
  } catch (err) {
    console.warn(
      `[UTF8] Processing error: ${err.message}`
    );

    return output;
  }
}

// ===============================
// API: Initialize session
// ===============================

app.post("/prolog/init-session", async (req, res) => {
  const { userId } = req.body;

  if (!userId) {
    return res.status(400).json({
      success: false,
      error: "No userId provided"
    });
  }

  try {
    let session = userSessions.get(userId);

    if (!session) {
      session = createPrologProcess(userId);
      userSessions.set(userId, session);

      await enqueueSessionCommand(
        session,
        `init_session('${String(userId).replace(/'/g, "''")}')`,
        SESSION_INIT_TIMEOUT
      );

      session.initialized = true;
    }

    session.lastUsed = Date.now();

    res.json({
      success: true,
      message: "Session initialized",
      userId
    });
  } catch (err) {
    console.error(
      `[API][${userId}] Initialization error:`,
      err
    );

    const session = userSessions.get(userId);

    if (session) {
      terminateSession(session, "initialization error");
    }

    res.status(500).json({
      success: false,
      error: err.message
    });
  }
});

// ===============================
// API: End session
// ===============================

app.post("/prolog/end-session", async (req, res) => {
  const { userId } = req.body;

  if (!userId) {
    return res.status(400).json({
      success: false,
      error: "No userId provided"
    });
  }

  const session = userSessions.get(userId);

  if (session) {
    terminateSession(session, "user requested end");
  }

  res.json({
    success: true,
    message: "Session ended"
  });
});

// ===============================
// API: List active sessions
// ===============================

app.get("/prolog/list-sessions", (req, res) => {
  const sessions = Array.from(
    userSessions.entries()
  ).map(([userId, session]) => ({
    userId,
    domain: session.domain,
    lastUsed: new Date(session.lastUsed).toISOString(),
    active: isProcessAlive(session),
    initialized: session.initialized
  }));

  res.json({
    success: true,
    sessions,
    count: sessions.length
  });
});

// ===============================
// API: Select domain
// ===============================

app.post("/prolog/select-domain", async (req, res) => {
  const { domain, userId } = req.body;

  console.log(
    `[API][${userId}] Selecting domain: "${domain}"`
  );

  if (!domain || !userId) {
    return res.status(400).json({
      success: false,
      error: "domain and userId are required"
    });
  }

  try {
    // 1. Download files.
    console.log(
      `[API][${userId}] Step 1: Downloading domain`
    );

    const loadedDomain = await loadDomain(domain);

    const prologPath = loadedDomain.directory
      .replace(/\\/g, "/");

    // 2. Create or reuse user session.
    let session = userSessions.get(userId);

    if (!session || !isProcessAlive(session)) {
      session = createPrologProcess(userId);
      userSessions.set(userId, session);

      await enqueueSessionCommand(
        session,
        `init_session('${String(userId).replace(/'/g, "''")}')`,
        SESSION_INIT_TIMEOUT
      );

      session.initialized = true;
    }

    // 3. Unload previous files.
    console.log(
      `[API][${userId}] Step 2: Unloading previous files`
    );

    try {
      await sendToProlog(
        userId,
        "unload_all",
        10000
      );
    } catch (err) {
      console.warn(
        `[API][${userId}] unload_all failed: ${err.message}`
      );

      throw new Error(
        `Could not unload previous Prolog files: ${err.message}`
      );
    }

    // 4. Set runtime directory.
    console.log(
      `[API][${userId}] Step 3: Setting runtime directory`
    );

    const setDirResult = await sendToProlog(
      userId,
      `set_runtime_dir('${prologPath}')`,
      10000
    );

    console.log(
      `[API][${userId}] Runtime directory response: ${setDirResult}`
    );

    // 5. Load files.
    console.log(
      `[API][${userId}] Step 4: Loading Prolog files`
    );

    const loadResult = await sendToProlog(
      userId,
      "load_all",
      30000
    );

    console.log(
      `[API][${userId}] Load result: ${loadResult}`
    );

    // Only mark the domain as loaded after successful commands.
    session.domain = domain;
    session.lastUsed = Date.now();

    res.json({
      success: true,
      message: `Domain '${domain}' loaded successfully`,
      files: processPrologOutput(loadResult),
      fileCount: loadedDomain.downloadedCount,
      fileNames: loadedDomain.fileNames,
      directory: prologPath
    });

  } catch (err) {
    console.error(
      `[API][${userId}] Domain loading failed:`,
      err
    );

    res.status(500).json({
      success: false,
      error: `Failed to load domain "${domain}"`,
      details: err.message
    });
  }
});

// ===============================
// API: Send Prolog command
// ===============================

app.post("/prolog/command", async (req, res) => {
  const { command, userId } = req.body;

  console.log(
    `[API][${userId}] Command: "${command}"`
  );

  if (
    typeof command !== "string" ||
    !command.trim()
  ) {
    return res.status(400).json({
      success: false,
      error: "No valid command provided"
    });
  }

  if (!userId) {
    return res.status(400).json({
      success: false,
      error: "No userId provided"
    });
  }

  const session = userSessions.get(userId);

  if (!session || !isProcessAlive(session)) {
    return res.status(400).json({
      success: false,
      error: "No active Prolog session. Please select a domain first."
    });
  }

  try {
    const output = await sendToProlog(
      userId,
      command,
      DEFAULT_TIMEOUT
    );

    res.json({
      success: true,
      output: processPrologOutput(output)
    });

  } catch (err) {
    console.error(
      `[API][${userId}] Command failed:`,
      err
    );

    res.status(500).json({
      success: false,
      error: err.message || "Failed to execute Prolog command"
    });
  }
});

// ===============================
// API: User session status
// ===============================

app.get("/prolog/user-status/:userId", (req, res) => {
  const { userId } = req.params;

  const session = userSessions.get(userId);

  if (!session || !isProcessAlive(session)) {
    return res.json({
      active: false,
      message: "No active session"
    });
  }

  res.json({
    active: true,
    userId,
    domain: session.domain,
    initialized: session.initialized,
    lastUsed: new Date(session.lastUsed).toISOString()
  });
});

// ===============================
// API: System status
// ===============================

app.get("/prolog/status", (req, res) => {
  try {
    const runtimeContents = fs.existsSync(RUNTIME_ROOT)
      ? fs.readdirSync(RUNTIME_ROOT)
      : [];

    res.json({
      success: true,

      server: {
        status: "running",
        port,
        activeSessions: userSessions.size,
        encoding: "utf8"
      },

      runtime: {
        exists: fs.existsSync(RUNTIME_ROOT),
        path: RUNTIME_ROOT,
        contents: runtimeContents
      }
    });

  } catch (err) {
    res.status(500).json({
      success: false,
      error: err.message
    });
  }
});

// ===============================
// Health check
// ===============================

app.get("/", (req, res) => {
  res.json({
    service: "Prolog API Server",
    status: "running",
    version: "2.0.0",
    encoding: "UTF-8",
    activeSessions: userSessions.size,

    endpoints: [
      "POST /prolog/init-session",
      "POST /prolog/end-session",
      "GET /prolog/list-sessions",
      "POST /prolog/select-domain",
      "POST /prolog/command",
      "GET /prolog/user-status/:userId",
      "GET /prolog/status"
    ]
  });
});

// ===============================
// Error handling

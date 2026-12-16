
const WebSocket = require("ws");
const express = require("express");
const cors = require("cors");
const { spawn } = require("child_process");
const fs = require("fs");
const path = require("path");
const crypto = require("crypto");
const { createClient } = require("@supabase/supabase-js");

const app = express();

const PORT = Number(process.env.PORT) || 10001;
const HOST = "0.0.0.0";

const BUCKET = "prolog-files";
const PROLOG_MAIN = path.join(__dirname, "prolog", "main.pl");

const SESSION_TIMEOUT = 30 * 60 * 1000;
const COMMAND_TIMEOUT = 30 * 1000;
const MAX_REQUEST_SIZE = "50mb";

app.use(cors());
app.use(express.json({ limit: MAX_REQUEST_SIZE }));

// ======================================================
// STARTUP DIAGNOSTICS
// ======================================================

console.log("========================================");
console.log("[SERVER] Starting Prolog API Server");
console.log("[SERVER] Node version:", process.version);
console.log("[SERVER] PORT:", PORT);
console.log("[SERVER] SWI-Prolog:", process.env.SWIPL_PATH || "swipl");
console.log("[SERVER] SUPABASE_URL exists:", !!process.env.SUPABASE_URL);
console.log("[SERVER] SUPABASE_SECRET_KEY exists:", !!process.env.SUPABASE_SECRET_KEY);
console.log("[SERVER] Prolog main:", PROLOG_MAIN);
console.log("========================================");

// ======================================================
// ENVIRONMENT VALIDATION
// ======================================================

const supabaseConfigured =
  !!process.env.SUPABASE_URL &&
  !!process.env.SUPABASE_SECRET_KEY;

if (!supabaseConfigured) {
  console.error(
    "[WARNING] Missing SUPABASE_URL or SUPABASE_SECRET_KEY."
  );

  console.error(
    "[WARNING] Supabase operations will be unavailable until configured."
  );
}

if (!fs.existsSync(PROLOG_MAIN)) {
  console.error(
    `[ERROR] Prolog main file not found: ${PROLOG_MAIN}`
  );
}

// ======================================================
// SUPABASE
// ======================================================

const supabase = supabaseConfigured
  ? createClient(
      process.env.SUPABASE_URL,
      process.env.SUPABASE_SECRET_KEY,
      {
        auth: {
          persistSession: false,
          autoRefreshToken: false
        },
        realtime: {
          transport: WebSocket
        }
      }
    )
  : null;

if (supabase) {
  console.log("[INIT] Supabase client initialized.");
}

// ======================================================
// RUNTIME DIRECTORIES
// ======================================================

const RUNTIME_ROOT = path.join(__dirname, "runtime");

fs.mkdirSync(RUNTIME_ROOT, { recursive: true });

console.log(`[INIT] Runtime directory: ${RUNTIME_ROOT}`);

// ======================================================
// SESSION STORAGE
// ======================================================

// userId -> individual Prolog session

const userSessions = new Map();

// Prevent multiple processes from being created
// simultaneously for the same user.

const sessionCreations = new Map();

// ======================================================
// VALIDATION
// ======================================================

function validateUserId(userId) {
  return (
    typeof userId === "string" &&
    userId.length > 0 &&
    userId.length <= 128 &&
    /^[a-zA-Z0-9_-]+$/.test(userId)
  );
}

function validateDomain(domain) {
  return (
    typeof domain === "string" &&
    domain.length > 0 &&
    domain.length <= 80 &&
    /^[a-zA-Z0-9_-]+$/.test(domain)
  );
}

function validateFileName(fileName) {
  return (
    typeof fileName === "string" &&
    fileName.length > 0 &&
    fileName.length <= 255 &&
    path.basename(fileName) === fileName &&
    /^[a-zA-Z0-9_.-]+\.pl$/i.test(fileName)
  );
}

// ======================================================
// PATH HELPERS
// ======================================================

function getUserRuntimeId(userId) {
  return crypto
    .createHash("sha256")
    .update(userId)
    .digest("hex")
    .slice(0, 24);
}

function getUserRuntimeDir(userId, domain) {
  return path.join(
    RUNTIME_ROOT,
    getUserRuntimeId(userId),
    domain
  );
}

// Escape a JavaScript string as a Prolog atom.

function toPrologAtom(value) {
  const escaped = String(value)
    .replace(/\\/g, "\\\\")
    .replace(/'/g, "\\'");

  return `'${escaped}'`;
}

// ======================================================
// GENERAL HELPERS
// ======================================================

function processPrologOutput(output) {
  if (!output) return "";

  return output
    .replace(/\r\n/g, "\n")
    .replace(/\r/g, "\n")
    .trim();
}

function delay(ms) {
  return new Promise(resolve => setTimeout(resolve, ms));
}

// ======================================================
// SESSION QUEUE
// ======================================================

// Commands for the same Prolog process must never
// execute simultaneously.

function runExclusive(session, callback) {
  const operation = session.queue.then(callback, callback);

  session.queue = operation.catch(() => {});

  return operation;
}

// ======================================================
// PROLOG OUTPUT HANDLING
// ======================================================

function tryResolvePendingCommand(session) {
  const pending = session.pendingCommand;

  if (!pending) return;

  const markerIndex = session.stdoutBuffer.indexOf(
    pending.marker
  );

  if (markerIndex === -1) return;

  const output = session.stdoutBuffer.slice(
    0,
    markerIndex
  );

  session.stdoutBuffer = session.stdoutBuffer.slice(
    markerIndex + pending.marker.length
  );

  clearTimeout(pending.timeout);

  session.pendingCommand = null;

  const stderr = session.stderrBuffer;
  session.stderrBuffer = "";

  const combinedOutput = [output, stderr]
    .filter(Boolean)
    .join("\n");

  pending.resolve(
    processPrologOutput(combinedOutput)
  );
}

// ======================================================
// CREATE PROLOG PROCESS
// ======================================================

function createPrologProcess(userId) {
  console.log(`[PROLOG][${userId}] Starting process.`);

  if (!fs.existsSync(PROLOG_MAIN)) {
    throw new Error(
      `Prolog main file does not exist: ${PROLOG_MAIN}`
    );
  }

  const prolog = spawn(
    process.env.SWIPL_PATH || "swipl",
    [
      "-q",
      "-s",
      PROLOG_MAIN
    ],
    {
      stdio: ["pipe", "pipe", "pipe"],
      env: {
        ...process.env,
        LANG: "en_US.UTF-8",
        LC_ALL: "en_US.UTF-8"
      }
    }
  );

  const session = {
    userId,
    prolog,

    domain: null,
    runtimeDir: null,

    stdoutBuffer: "",
    stderrBuffer: "",

    pendingCommand: null,

    queue: Promise.resolve(),

    lastUsed: Date.now(),

    ready: false,
    failed: false,
    closed: false
  };

  prolog.stdout.setEncoding("utf8");
  prolog.stderr.setEncoding("utf8");

  prolog.stdout.on("data", chunk => {
    session.stdoutBuffer += chunk;

    if (session.stdoutBuffer.length > 5_000_000) {
      session.stdoutBuffer =
        session.stdoutBuffer.slice(-1_000_000);
    }

    tryResolvePendingCommand(session);
  });

  prolog.stderr.on("data", chunk => {
    session.stderrBuffer += chunk;

    console.error(
      `[PROLOG STDERR][${userId}] ${chunk.trim()}`
    );

    tryResolvePendingCommand(session);
  });

  prolog.on("spawn", () => {
    session.ready = true;

    console.log(
      `[PROLOG][${userId}] Process started.`
    );
  });

  prolog.on("error", error => {
    session.failed = true;

    console.error(
      `[PROLOG][${userId}] Process error:`,
      error
    );

    if (session.pendingCommand) {
      clearTimeout(session.pendingCommand.timeout);

      session.pendingCommand.reject(error);
      session.pendingCommand = null;
    }

    if (userSessions.get(userId) === session) {
      userSessions.delete(userId);
    }
  });

  prolog.on("exit", (code, signal) => {
    session.closed = true;
    session.failed = true;

    console.log(
      `[PROLOG][${userId}] Process exited. Code: ${code}, signal: ${signal}`
    );

    if (session.pendingCommand) {
      clearTimeout(session.pendingCommand.timeout);

      session.pendingCommand.reject(
        new Error("Prolog process terminated unexpectedly.")
      );

      session.pendingCommand = null;
    }

    if (userSessions.get(userId) === session) {
      userSessions.delete(userId);
    }
  });

  return session;
}

// ======================================================
// EXECUTE PROLOG COMMAND
// ======================================================

async function executeProlog(
  session,
  command,
  timeout = COMMAND_TIMEOUT
) {
  if (!session || session.failed || session.closed) {
    throw new Error("Prolog session is not available.");
  }

  if (!session.ready || !session.prolog.stdin.writable) {
    throw new Error("Prolog process is not ready.");
  }

  const cleanCommand = String(command || "").trim();

  if (!cleanCommand) {
    throw new Error("Empty Prolog command.");
  }

  // Remove only the final period.
  const goal = cleanCommand.replace(/\.\s*$/, "");

  if (!goal) {
    throw new Error("Invalid Prolog command.");
  }

  const marker =
    `__PROLOG_END_${crypto.randomUUID().replace(/-/g, "")}__`;

  const wrappedCommand = `
catch(
  (
    term_variables((${goal}), Vars),
    findall(Vars, (${goal}), Solutions),
    (
      Solutions = []
      -> writeln('false.')
      ;  (
           Vars = []
           -> writeln('true.')
           ;  (
                write('Solutions: '),
                write_term(Solutions, [quoted(true), portray(true)]),
                nl
              )
         )
    )
  ),
  Error,
  (
    print_message(error, Error),
    writeln('PROLOG_COMMAND_ERROR')
  )
),
format('${marker}').
`;

  return new Promise((resolve, reject) => {
    const timeoutHandle = setTimeout(() => {
      session.pendingCommand = null;
      session.failed = true;

      console.error(
        `[PROLOG][${session.userId}] Command timeout: ${goal}`
      );

      session.prolog.kill();

      reject(
        new Error(
          `Prolog command timed out after ${timeout} ms.`
        )
      );
    }, timeout);

    session.pendingCommand = {
      marker,
      resolve,
      reject,
      timeout: timeoutHandle
    };

    session.lastUsed = Date.now();

    console.log(
      `[PROLOG][${session.userId}] Executing: ${goal}`
    );

    session.prolog.stdin.write(
      wrappedCommand,
      "utf8",
      error => {
        if (error && session.pendingCommand) {
          clearTimeout(timeoutHandle);

          session.pendingCommand = null;

          reject(error);
        }
      }
    );
  });
}

// ======================================================
// GET OR CREATE USER SESSION
// ======================================================

async function getOrCreateSession(userId) {
  let session = userSessions.get(userId);

  if (session && !session.failed && !session.closed) {
    return session;
  }

  if (sessionCreations.has(userId)) {
    return sessionCreations.get(userId);
  }

  const creation = (async () => {
    session = createPrologProcess(userId);

    userSessions.set(userId, session);

    const startTime = Date.now();

    while (!session.ready) {
      if (session.failed || session.closed) {
        throw new Error(
          "Unable to start SWI-Prolog process."
        );
      }

      if (Date.now() - startTime > 10000) {
        session.prolog.kill();

        throw new Error(
          "SWI-Prolog startup timeout."
        );
      }

      await delay(50);
    }

    session.lastUsed = Date.now();

    // Initialize this user's Prolog session.

    await executeProlog(
      session,
      `init_session(${toPrologAtom(userId)})`,
      10000
    );

    console.log(
      `[SESSION][${userId}] Initialized.`
    );

    return session;
  })();

  sessionCreations.set(userId, creation);

  try {
    return await creation;
  } finally {
    sessionCreations.delete(userId);
  }
}

// ======================================================
// SEND COMMAND TO PROLOG
// ======================================================

async function sendToProlog(
  userId,
  command,
  timeout = COMMAND_TIMEOUT
) {
  const session = await getOrCreateSession(userId);

  return runExclusive(session, async () => {
    session.lastUsed = Date.now();

    return executeProlog(
      session,
      command,
      timeout
    );
  });
}

// ======================================================
// SUPABASE STORAGE HELPERS
// ======================================================

async function listPrologFiles(storageFolder) {
  if (!supabase) {
    throw new Error(
      "Supabase is not configured. Check SUPABASE_URL and SUPABASE_SECRET_KEY."
    );
  }

  const { data, error } = await supabase
    .storage
    .from(BUCKET)
    .list(storageFolder, {
      limit: 1000,
      sortBy: {
        column: "name",
        order: "asc"
      }
    });

  if (error) {
    throw new Error(
      `Cannot list ${storageFolder}: ${error.message}`
    );
  }

  return (data || []).filter(file =>
    file.name &&
    file.name.toLowerCase().endsWith(".pl")
  );
}

async function downloadPrologFile(
  storagePath,
  localPath
) {
  const { data, error } = await supabase
    .storage
    .from(BUCKET)
    .download(storagePath);

  if (error) {
    throw new Error(
      `Cannot download ${storagePath}: ${error.message}`
    );
  }

  if (!data) {
    throw new Error(
      `Empty file received: ${storagePath}`
    );
  }

  const buffer = Buffer.from(
    await data.arrayBuffer()
  );

  fs.writeFileSync(localPath, buffer);

  console.log(
    `[DOWNLOAD] ${storagePath} -> ${localPath} (${buffer.length} bytes)`
  );
}

// ======================================================
// LOAD DOMAIN FOR ONE USER
// ======================================================

// Supabase Storage structure:
//
// prolog-files/
//   animals/
//     animals.pl
//     mammals.pl
//
//   balkan/
//     file1.pl
//     file2.pl
//     file3.pl
//
//   geography/
//     geography.pl
//
// All .pl files directly inside the selected domain
// are shared and available to every user.
//
// Each user receives a separate local copy.

async function loadDomain(domain, userId) {
  if (!validateDomain(domain)) {
    throw new Error("Invalid domain name.");
  }

  if (!validateUserId(userId)) {
    throw new Error("Invalid user ID.");
  }

  const domainDir = getUserRuntimeDir(
    userId,
    domain
  );

  console.log(
    `[DOMAIN][${userId}] Loading domain: ${domain}`
  );

  // Clean this user's runtime directory.

  fs.rmSync(domainDir, {
    recursive: true,
    force: true
  });

  fs.mkdirSync(domainDir, {
    recursive: true
  });

  // All .pl files directly inside the selected domain
  // are shared and available to every user.

  const files = await listPrologFiles(domain);

  if (files.length === 0) {
    console.warn(
      `[DOMAIN][${userId}] No Prolog files found in ${domain}`
    );

    return {
      directory: domainDir,
      files: [],
      commonFiles: [],
      studentFiles: []
    };
  }

  // Validate filenames and prevent duplicate names.

  const fileNames = new Set();

  for (const file of files) {
    if (!validateFileName(file.name)) {
      throw new Error(
        `Invalid Prolog filename: ${file.name}`
      );
    }

    if (fileNames.has(file.name)) {
      throw new Error(
        `Duplicate filename: ${file.name}`
      );
    }

    fileNames.add(file.name);
  }

  // Download all domain files into this user's
  // isolated runtime directory.

  for (const file of files) {
    const storagePath = `${domain}/${file.name}`;
    const localPath = path.join(
      domainDir,
      file.name
    );

    await downloadPrologFile(
      storagePath,
      localPath
    );
  }

  const downloadedFiles = fs
    .readdirSync(domainDir)
    .filter(file =>
      file.toLowerCase().endsWith(".pl")
    )
    .sort();

  console.log(
    `[DOMAIN][${userId}] Successfully downloaded ${downloadedFiles.length} files`
  );

  return {
    directory: domainDir,
    files: downloadedFiles,
    commonFiles: downloadedFiles,
    studentFiles: []
  };
}

// ======================================================
// END USER SESSION
// ======================================================

async function endUserSession(userId) {
  const session = userSessions.get(userId);

  if (!session) {
    return false;
  }

  try {
    await runExclusive(session, async () => {
      if (!session.failed && !session.closed) {
        try {
          await executeProlog(
            session,
            "end_session",
            3000
          );
        } catch (error) {
          console.warn(
            `[SESSION][${userId}] Graceful shutdown failed: ${error.message}`
          );
        }
      }
    });
  } catch (error) {
    console.warn(
      `[SESSION][${userId}] Shutdown queue error: ${error.message}`
    );
  }

  if (!session.closed) {
    session.prolog.kill();
  }

  if (userSessions.get(userId) === session) {
    userSessions.delete(userId);
  }

  console.log(
    `[SESSION][${userId}] Ended.`
  );

  return true;
}

// ======================================================
// CLEANUP INACTIVE SESSIONS
// ======================================================

let cleanupRunning = false;

async function cleanupOldSessions() {
  if (cleanupRunning) return;

  cleanupRunning = true;

  try {
    const now = Date.now();

    for (const [userId, session] of userSessions.entries()) {
      if (now - session.lastUsed > SESSION_TIMEOUT) {
        console.log(
          `[CLEANUP] Inactive session: ${userId}`
        );

        await endUserSession(userId);
      }
    }
  } catch (error) {
    console.error(
      "[CLEANUP] Error:",
      error
    );
  } finally {
    cleanupRunning = false;
  }
}

const cleanupTimer = setInterval(
  cleanupOldSessions,
  5 * 60 * 1000
);

cleanupTimer.unref();

// ======================================================
// API: INITIALIZE SESSION
// ======================================================

app.post("/prolog/init-session", async (req, res) => {
  const { userId } = req.body;

  if (!validateUserId(userId)) {
    return res.status(400).json({
      success: false,
      error: "Invalid or missing userId."
    });
  }

  try {
    await getOrCreateSession(userId);

    return res.json({
      success: true,
      message: "Session initialized.",
      userId
    });
  } catch (error) {
    console.error(
      `[API][${userId}] Init error:`,
      error
    );

    return res.status(500).json({
      success: false,
      error: error.message
    });
  }
});

// ======================================================
// API: END SESSION
// ======================================================

app.post("/prolog/end-session", async (req, res) => {
  const { userId } = req.body;

  if (!validateUserId(userId)) {
    return res.status(400).json({
      success: false,
      error: "Invalid or missing userId."
    });
  }

  try {
    await endUserSession(userId);

    return res.json({
      success: true,
      message: "Session ended."
    });
  } catch (error) {
    console.error(
      `[API][${userId}] End session error:`,
      error
    );

    return res.status(500).json({
      success: false,
      error: error.message
    });
  }
});

// ======================================================
// API: LIST ACTIVE SESSIONS
// ======================================================

app.get("/prolog/list-sessions", (req, res) => {
  const sessions = Array.from(
    userSessions.entries()
  ).map(([userId, session]) => ({
    userId,
    domain: session.domain,
    lastUsed: new Date(
      session.lastUsed
    ).toISOString(),
    active:
      !session.failed &&
      !session.closed &&
      session.ready
  }));

  return res.json({
    success: true,
    sessions,
    count: sessions.length
  });
});

// ======================================================
// API: SELECT DOMAIN
// ======================================================

app.post("/prolog/select-domain", async (req, res) => {
  const { domain, userId } = req.body;

  if (!validateDomain(domain)) {
    return res.status(400).json({
      success: false,
      error: "Invalid or missing domain."
    });
  }

  if (!validateUserId(userId)) {
    return res.status(400).json({
      success: false,
      error: "Invalid or missing userId."
    });
  }

  console.log(
    `[API][${userId}] Selecting domain: ${domain}`
  );

  try {
    const session = await getOrCreateSession(userId);

    // Keep the entire domain switch atomic.

    const result = await runExclusive(
      session,
      async () => {
        session.lastUsed = Date.now();

        // First unload the previous domain's files.
        // This happens before deleting its local files.

        await executeProlog(
          session,
          "unload_all",
          10000
        );

        // Download all shared files from the selected
        // domain into this user's runtime directory.

        const domainData = await loadDomain(
          domain,
          userId
        );

        const prologPath = domainData.directory
          .replace(/\\/g, "/");

        // Configure the new runtime directory.

        await executeProlog(
          session,
          `set_runtime_dir(${toPrologAtom(prologPath)})`,
          10000
        );

        // Load all .pl files from the new directory.

        const loadOutput = await executeProlog(
          session,
          "load_all",
          COMMAND_TIMEOUT
        );

        session.domain = domain;
        session.runtimeDir = domainData.directory;
        session.lastUsed = Date.now();

        return {
          loadOutput,
          domainData,
          prologPath
        };
      }
    );

    console.log(
      `[API][${userId}] Domain ${domain} loaded successfully.`
    );

    return res.json({
      success: true,
      message: `Domain '${domain}' loaded successfully.`,
      domain,
      files: result.domainData.files,
      commonFiles: result.domainData.commonFiles,
      studentFiles: result.domainData.studentFiles,
      output: processPrologOutput(result.loadOutput),
      directory: result.prologPath
    });
  } catch (error) {
    console.error(
      `[API][${userId}] Domain loading error:`,
      error
    );

    return res.status(500).json({
      success: false,
      error: `Failed to load domain '${domain}'.`,
      details: error.message
    });
  }
});

// ======================================================
// API: EXECUTE PROLOG COMMAND
// ======================================================

app.post("/prolog/command", async (req, res) => {
  const { command, userId } = req.body;

  if (
    typeof command !== "string" ||
    !command.trim()
  ) {
    return res.status(400).json({
      success: false,
      error: "No Prolog command provided."
    });
  }

  if (!validateUserId(userId)) {
    return res.status(400).json({
      success: false,
      error: "Invalid or missing userId."
    });
  }

  const session = userSessions.get(userId);

  if (!session || !session.domain) {
    return res.status(400).json({
      success: false,
      error: "No active domain. Please select a domain first."
    });
  }

  try {
    const output = await sendToProlog(
      userId,
      command,
      COMMAND_TIMEOUT
    );

    return res.json({
      success: true,
      output: processPrologOutput(output),
      domain: session.domain
    });
  } catch (error) {
    console.error(
      `[API][${userId}] Command error:`,
      error
    );

    return res.status(500).json({
      success: false,
      error:
        error.message ||
        "Failed to execute Prolog command."
    });
  }
});

// ======================================================
// API: USER SESSION STATUS
// ======================================================

app.get(
  "/prolog/user-status/:userId",
  (req, res) => {
    const { userId } = req.params;

    if (!validateUserId(userId)) {
      return res.status(400).json({
        success: false,
        error: "Invalid userId."
      });
    }

    const session = userSessions.get(userId);

    if (!session) {
      return res.json({
        active: false,
        message: "No active session."
      });
    }

    return res.json({
      active:
        !session.failed &&
        !session.closed &&
        session.ready,
      userId,
      domain: session.domain,
      lastUsed: new Date(
        session.lastUsed
      ).toISOString()
    });
  }
);

// ======================================================
// API: SYSTEM STATUS
// ======================================================

app.get("/prolog/status", (req, res) => {
  try {
    const runtimeContents = fs.existsSync(RUNTIME_ROOT)
      ? fs.readdirSync(RUNTIME_ROOT)
      : [];

    return res.json({
      success: true,

      server: {
        status: "running",
        port: PORT,
        activeSessions: userSessions.size,
        encoding: "utf8"
      },

      supabase: {
        configured: !!supabase
      },

      runtime: {
        exists: fs.existsSync(RUNTIME_ROOT),
        path: RUNTIME_ROOT,
        contents: runtimeContents
      },

      prolog: {
        executable: process.env.SWIPL_PATH || "swipl",
        mainFileExists: fs.existsSync(PROLOG_MAIN)
      }
    });
  } catch (error) {
    console.error(
      "[API] Status error:",
      error
    );

    return res.status(500).json({
      success: false,
      error: error.message
    });
  }
});

// ======================================================
// HEALTH CHECK
// ======================================================

app.get("/", (req, res) => {
  return res.json({
    service: "Prolog API Server",
    status: "running",
    version: "2.1.0",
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

// ======================================================
// ERROR HANDLING
// ======================================================

app.use((err, req, res, next) => {
  console.error(
    "[ERROR] Unhandled server error:",
    err
  );

  if (res.headersSent) {
    return next(err);
  }

  return res.status(500).json({
    success: false,
    error: "Internal server error.",
    message: err.message
  });
});

// ======================================================
// GRACEFUL SHUTDOWN
// ======================================================

let shuttingDown = false;

async function shutdown(signal) {
  if (shuttingDown) return;

  shuttingDown = true;

  console.log(
    `[SERVER] Received ${signal}. Shutting down...`
  );

  clearInterval(cleanupTimer);

  const userIds = Array.from(
    userSessions.keys()
  );

  await Promise.allSettled(
    userIds.map(userId =>
      endUserSession(userId)
    )
  );

  console.log(
    "[SERVER] All Prolog sessions closed."
  );

  process.exit(0);
}

process.on("SIGTERM", () => shutdown("SIGTERM"));
process.on("SIGINT", () => shutdown("SIGINT"));

// ======================================================
// START SERVER
// ======================================================

const server = app.listen(PORT, HOST, () => {
  console.log("----------------------------------------");
  console.log("[SERVER] Prolog API Server started.");
  console.log(`[SERVER] Host: ${HOST}`);
  console.log(`[SERVER] Port: ${PORT}`);
  console.log(`[SERVER] Runtime: ${RUNTIME_ROOT}`);
  console.log(`[SERVER] Prolog main: ${PROLOG_MAIN}`);
  console.log("[SERVER] UTF-8 enabled.");
  console.log("[SERVER] Per-user Prolog processes enabled.");
  console.log("[SERVER] Per-user domain isolation enabled.");
  console.log("[SERVER] Shared domain files enabled.");
  console.log("----------------------------------------");
});

server.on("error", error => {
  console.error(
    "[SERVER] Listen error:",
    error
  );

  process.exit(1);
});

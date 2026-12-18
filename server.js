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
const SWIPL_PATH = process.env.SWIPL_PATH || "swipl";

const SESSION_TIMEOUT = 30 * 60 * 1000;
const COMMAND_TIMEOUT = 30 * 1000;
const INTERACTIVE_TIMEOUT = 10 * 60 * 1000;
const STARTUP_TIMEOUT = 10 * 1000;

const MAX_REQUEST_SIZE = "50mb";
const MAX_OUTPUT_SIZE = 5_000_000;
const MAX_COMMAND_SIZE = 100_000;
const MAX_INTERACTIVE_INPUT_SIZE = 10_000;

app.use(cors());
app.use(express.json({ limit: MAX_REQUEST_SIZE }));

// ======================================================
// ENVIRONMENT
// ======================================================

const SUPABASE_URL = process.env.SUPABASE_URL;
const SUPABASE_KEY =
  process.env.SUPABASE_SECRET_KEY ||
  process.env.SUPABASE_SERVICE_ROLE_KEY;

const supabaseConfigured = Boolean(SUPABASE_URL && SUPABASE_KEY);

console.log("========================================");
console.log("[SERVER] Starting Prolog API Server");
console.log("[SERVER] Node version:", process.version);
console.log("[SERVER] PORT:", PORT);
console.log("[SERVER] SWI-Prolog:", SWIPL_PATH);
console.log("[SERVER] SUPABASE_URL exists:", Boolean(SUPABASE_URL));
console.log("[SERVER] SUPABASE key exists:", Boolean(SUPABASE_KEY));
console.log("[SERVER] Prolog main:", PROLOG_MAIN);
console.log("========================================");

if (!SUPABASE_URL) {
  console.error("[CONFIG] Missing SUPABASE_URL.");
}

if (!SUPABASE_KEY) {
  console.error(
    "[CONFIG] Missing SUPABASE_SECRET_KEY or SUPABASE_SERVICE_ROLE_KEY."
  );
}

if (!fs.existsSync(PROLOG_MAIN)) {
  console.error(`[CONFIG] Prolog main file not found: ${PROLOG_MAIN}`);
}

// ======================================================
// SUPABASE
// ======================================================

const supabase = supabaseConfigured
  ? createClient(SUPABASE_URL, SUPABASE_KEY, {
      auth: {
        persistSession: false,
        autoRefreshToken: false
      },
      realtime: {
        transport: WebSocket
      }
    })
  : null;

if (supabase) {
  console.log("[INIT] Supabase client initialized.");
}

// ======================================================
// RUNTIME DIRECTORIES
// ======================================================

const RUNTIME_ROOT = path.join(__dirname, "runtime");

fs.mkdirSync(RUNTIME_ROOT, { recursive: true });

console.log("[INIT] Runtime directory:", RUNTIME_ROOT);

// ======================================================
// SESSION STORAGE
// ======================================================

const userSessions = new Map();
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

function validateCommand(command) {
  return (
    typeof command === "string" &&
    command.trim().length > 0 &&
    command.length <= MAX_COMMAND_SIZE
  );
}

function validateCommandId(commandId) {
  return (
    typeof commandId === "string" &&
    /^[a-f0-9-]{36}$/i.test(commandId)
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
  return path.join(RUNTIME_ROOT, getUserRuntimeId(userId), domain);
}

function toPrologAtom(value) {
  const escaped = String(value)
    .replace(/\\/g, "\\\\")
    .replace(/'/g, "\\'")
    .replace(/\n/g, "\\n")
    .replace(/\r/g, "\\r")
    .replace(/\t/g, "\\t");

  return `'${escaped}'`;
}

function createMarker(prefix = "PROLOG_END") {
  return `__${prefix}_${crypto.randomUUID().replace(/-/g, "")}__`;
}

function getDomainFiles(runtimeDir) {
  if (!runtimeDir || !fs.existsSync(runtimeDir)) {
    return [];
  }

  return fs
    .readdirSync(runtimeDir)
    .filter(file => {
      const fullPath = path.join(runtimeDir, file);

      return (
        fs.existsSync(fullPath) &&
        fs.statSync(fullPath).isFile() &&
        file.toLowerCase().endsWith(".pl")
      );
    })
    .sort();
}

function fileExistsInDomain(session, fileName) {
  if (!validateFileName(fileName)) {
    return false;
  }

  if (!session.runtimeDir) {
    return false;
  }

  const filePath = path.join(session.runtimeDir, fileName);

  return (
    fs.existsSync(filePath) &&
    fs.statSync(filePath).isFile()
  );
}

// ======================================================
// GENERAL HELPERS
// ======================================================

function processPrologOutput(output) {
  if (!output) return "";

  return String(output)
    .replace(/\r\n/g, "\n")
    .replace(/\r/g, "\n");
}

function delay(ms) {
  return new Promise(resolve => setTimeout(resolve, ms));
}

function isSessionAvailable(session) {
  return Boolean(
    session &&
      session.ready &&
      !session.failed &&
      !session.closed &&
      session.prolog &&
      session.prolog.stdin &&
      session.prolog.stdin.writable
  );
}

function getSession(userId) {
  return userSessions.get(userId) || null;
}

function isInteractiveRunning(session) {
  return session?.activeCommand?.status === "running";
}

// ======================================================
// SESSION QUEUE
// ======================================================

function runExclusive(session, callback) {
  const operation = session.queue.then(callback, callback);

  session.queue = operation.catch(() => {});

  return operation;
}

// ======================================================
// OUTPUT BUFFER
// ======================================================

function appendOutput(session, chunk) {
  session.stdoutBuffer += chunk;

  if (session.stdoutBuffer.length > MAX_OUTPUT_SIZE) {
    session.stdoutBuffer = session.stdoutBuffer.slice(-MAX_OUTPUT_SIZE);
  }
}

function appendErrorOutput(session, chunk) {
  session.stderrBuffer += chunk;

  if (session.stderrBuffer.length > MAX_OUTPUT_SIZE) {
    session.stderrBuffer = session.stderrBuffer.slice(-MAX_OUTPUT_SIZE);
  }
}

function getCombinedOutput(session) {
  return [session.stdoutBuffer, session.stderrBuffer]
    .filter(Boolean)
    .join("\n");
}

// ======================================================
// INTERACTIVE TIMEOUT
// ======================================================

function clearInteractiveTimeout(session) {
  if (session.activeCommand?.timeout) {
    clearTimeout(session.activeCommand.timeout);
    session.activeCommand.timeout = null;
  }
}

function refreshInteractiveTimeout(session) {
  const active = session.activeCommand;

  if (!active || active.status !== "running") {
    return;
  }

  clearInteractiveTimeout(session);

  active.timeout = setTimeout(() => {
    if (
      session.activeCommand !== active ||
      active.status !== "running"
    ) {
      return;
    }

    active.status = "error";
    active.error = "Interactive Prolog program timed out.";
    active.finishedAt = Date.now();

    console.error(
      `[PROLOG][${session.userId}] Interactive timeout: ${active.command}`
    );

    session.failed = true;
    session.ready = false;

    if (session.prolog && !session.prolog.killed) {
      session.prolog.kill("SIGKILL");
    }
  }, INTERACTIVE_TIMEOUT);
}

// ======================================================
// PROLOG OUTPUT HANDLING
// ======================================================

function tryResolvePendingCommand(session) {
  const pending = session.pendingCommand;

  if (pending) {
    const markerIndex = session.stdoutBuffer.indexOf(pending.marker);

    if (markerIndex === -1) {
      return;
    }

    const output = session.stdoutBuffer.slice(0, markerIndex);

    session.stdoutBuffer = session.stdoutBuffer.slice(
      markerIndex + pending.marker.length
    );

    clearTimeout(pending.timeout);
    session.pendingCommand = null;

    const combinedOutput = [
      output,
      pending.includeStderr ? session.stderrBuffer : ""
    ]
      .filter(Boolean)
      .join("\n");

    if (pending.includeStderr) {
      session.stderrBuffer = "";
    }

    pending.resolve(processPrologOutput(combinedOutput));

    return;
  }

  const active = session.activeCommand;

  if (!active || active.status !== "running") {
    return;
  }

  const markerIndex = session.stdoutBuffer.indexOf(active.marker);

  if (markerIndex === -1) {
    active.output = processPrologOutput(
      getCombinedOutput(session)
    );

    return;
  }

  const output = session.stdoutBuffer.slice(0, markerIndex);

  session.stdoutBuffer = session.stdoutBuffer.slice(
    markerIndex + active.marker.length
  );

  clearInteractiveTimeout(session);

  active.output = processPrologOutput(
    [output, session.stderrBuffer]
      .filter(Boolean)
      .join("\n")
  );

  session.stderrBuffer = "";

  active.status = "completed";
  active.finishedAt = Date.now();

  console.log(
    `[PROLOG][${session.userId}] Interactive command completed: ${active.command}`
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
    SWIPL_PATH,
    ["-q", "-s", PROLOG_MAIN],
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
    activeCommand: null,

    queue: Promise.resolve(),

    lastUsed: Date.now(),

    ready: false,
    failed: false,
    closed: false
  };

  prolog.stdout.setEncoding("utf8");
  prolog.stderr.setEncoding("utf8");

  prolog.stdout.on("data", chunk => {
    appendOutput(session, chunk);
    tryResolvePendingCommand(session);
  });

  prolog.stderr.on("data", chunk => {
    appendErrorOutput(session, chunk);

    console.error(
      `[PROLOG STDERR][${userId}] ${String(chunk).trim()}`
    );

    tryResolvePendingCommand(session);
  });

  prolog.on("spawn", () => {
    session.ready = true;

    console.log(`[PROLOG][${userId}] Process started.`);
  });

  prolog.on("error", error => {
    session.failed = true;
    session.ready = false;

    console.error(
      `[PROLOG][${userId}] Process error:`,
      error
    );

    if (session.pendingCommand) {
      clearTimeout(session.pendingCommand.timeout);

      session.pendingCommand.reject(error);
      session.pendingCommand = null;
    }

    if (session.activeCommand) {
      clearInteractiveTimeout(session);

      if (session.activeCommand.status === "running") {
        session.activeCommand.status = "error";
        session.activeCommand.error = error.message;
        session.activeCommand.finishedAt = Date.now();
      }
    }

    if (userSessions.get(userId) === session) {
      userSessions.delete(userId);
    }
  });

  prolog.on("exit", (code, signal) => {
    session.closed = true;
    session.failed = true;
    session.ready = false;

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

    if (session.activeCommand) {
      clearInteractiveTimeout(session);

      if (session.activeCommand.status === "running") {
        session.activeCommand.status = "error";
        session.activeCommand.error =
          "Prolog process terminated unexpectedly.";
        session.activeCommand.finishedAt = Date.now();
      }
    }

    if (userSessions.get(userId) === session) {
      userSessions.delete(userId);
    }
  });

  return session;
}

// ======================================================
// EXECUTE NORMAL PROLOG COMMAND
// ======================================================

async function executeProlog(
  session,
  command,
  timeout = COMMAND_TIMEOUT
) {
  if (!isSessionAvailable(session)) {
    throw new Error("Prolog session is not available.");
  }

  if (isInteractiveRunning(session)) {
    throw new Error(
      "An interactive Prolog program is currently running."
    );
  }

  if (session.pendingCommand) {
    throw new Error(
      "Another Prolog command is already running."
    );
  }

  const cleanCommand = String(command || "").trim();

  if (!cleanCommand) {
    throw new Error("Empty Prolog command.");
  }

  if (cleanCommand.length > MAX_COMMAND_SIZE) {
    throw new Error("Prolog command is too long.");
  }

  const goal = cleanCommand.replace(/\.\s*$/, "");

  if (!goal) {
    throw new Error("Invalid Prolog command.");
  }

  const marker = createMarker();

  const wrappedCommand =
    [
      `user:api_execute_atom(${toPrologAtom(goal)}),`,
      `format('${marker}~n').`
    ].join("\n") + "\n";

  return new Promise((resolve, reject) => {
    const timeoutHandle = setTimeout(() => {
      if (session.pendingCommand?.marker !== marker) {
        return;
      }

      const pending = session.pendingCommand;

      session.pendingCommand = null;

      clearTimeout(pending.timeout);

      session.failed = true;
      session.ready = false;

      console.error(
        `[PROLOG][${session.userId}] Command timeout: ${goal}`
      );

      if (session.prolog && !session.prolog.killed) {
        session.prolog.kill("SIGKILL");
      }

      reject(
        new Error(`Prolog command timed out after ${timeout} ms.`)
      );
    }, timeout);

    session.pendingCommand = {
      marker,
      resolve,
      reject,
      timeout: timeoutHandle,
      includeStderr: true
    };

    session.lastUsed = Date.now();

    console.log(
      `[PROLOG][${session.userId}] Executing: ${goal}`
    );

    session.prolog.stdin.write(
      wrappedCommand,
      "utf8",
      error => {
        if (
          error &&
          session.pendingCommand?.marker === marker
        ) {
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
  if (!validateUserId(userId)) {
    throw new Error("Invalid user ID.");
  }

  if (sessionCreations.has(userId)) {
    return sessionCreations.get(userId);
  }

  const existingSession = userSessions.get(userId);

  if (isSessionAvailable(existingSession)) {
    return existingSession;
  }

  if (existingSession) {
    clearInteractiveTimeout(existingSession);

    if (
      existingSession.prolog &&
      !existingSession.prolog.killed
    ) {
      existingSession.prolog.kill("SIGKILL");
    }

    userSessions.delete(userId);
  }

  const creation = (async () => {
    const session = createPrologProcess(userId);
    const startTime = Date.now();

    while (!session.ready) {
      if (session.failed || session.closed) {
        throw new Error(
          "Unable to start SWI-Prolog process."
        );
      }

      if (Date.now() - startTime > STARTUP_TIMEOUT) {
        session.failed = true;
        session.ready = false;

        session.prolog.kill("SIGKILL");

        throw new Error("SWI-Prolog startup timeout.");
      }

      await delay(50);
    }

    await executeProlog(
      session,
      `init_session(${toPrologAtom(userId)})`,
      STARTUP_TIMEOUT
    );

    session.lastUsed = Date.now();

    userSessions.set(userId, session);

    console.log(
      `[SESSION][${userId}] Initialized successfully.`
    );

    return session;
  })();

  sessionCreations.set(userId, creation);

  try {
    return await creation;
  } catch (error) {
    console.error(
      `[SESSION][${userId}] Creation failed:`,
      error
    );

    const failedSession = userSessions.get(userId);

    if (
      failedSession &&
      failedSession.userId === userId
    ) {
      userSessions.delete(userId);
    }

    throw error;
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
    if (!isSessionAvailable(session)) {
      throw new Error("Prolog session is not available.");
    }

    if (isInteractiveRunning(session)) {
      throw new Error(
        "An interactive program is waiting for input. Complete or cancel it first."
      );
    }

    session.lastUsed = Date.now();

    return executeProlog(session, command, timeout);
  });
}

// ======================================================
// INTERACTIVE COMMAND HELPERS
// ======================================================

function normalizeInteractiveInput(value) {
  if (
    typeof value !== "string" &&
    typeof value !== "number"
  ) {
    throw new Error("Invalid interactive input.");
  }

  let input = String(value).trim();

  if (!input) {
    throw new Error("Input cannot be empty.");
  }

  if (input.length > MAX_INTERACTIVE_INPUT_SIZE) {
    throw new Error("Input is too long.");
  }

  // read/1 очаква Prolog терм, завършващ с точка.
  if (!input.endsWith(".")) {
    input += ".";
  }

  return `${input}\n`;
}

function getInteractiveStatus(session) {
  const active = session.activeCommand;

  if (!active) {
    return {
      active: false,
      status: "idle",
      output: ""
    };
  }

  if (active.status === "running") {
    active.output = processPrologOutput(
      getCombinedOutput(session)
    );
  }

  return {
    active: active.status === "running",

    commandId: active.commandId,
    command: active.command,

    fileName: active.fileName || null,

    status: active.status,

    output: active.output || "",
    error: active.error || null,

    startedAt: active.startedAt,
    finishedAt: active.finishedAt || null
  };
}

// ======================================================
// ACTIVATE PROLOG FILE
// ======================================================

async function activatePrologFile(session, fileName) {
  if (!validateFileName(fileName)) {
    throw new Error("Invalid Prolog filename.");
  }

  if (!session.domain || !session.runtimeDir) {
    throw new Error("No active domain selected.");
  }

  if (!fileExistsInDomain(session, fileName)) {
    throw new Error(
      `Prolog file '${fileName}' does not exist in the selected domain.`
    );
  }

  console.log(
    `[PROLOG][${session.userId}] Activating file: ${fileName}`
  );

  const output = await executeProlog(
    session,
    `consult_file(${toPrologAtom(fileName)})`,
    COMMAND_TIMEOUT
  );

  if (
    output.includes("PROLOG_COMMAND_ERROR") ||
    /(?:^|\n)\s*false\.\s*$/i.test(output)
  ) {
    throw new Error(
      `Could not activate Prolog file '${fileName}'. Output: ${output}`
    );
  }

  console.log(
    `[PROLOG][${session.userId}] File activated: ${fileName}`
  );

  return output;
}

// ======================================================
// START INTERACTIVE PROLOG PROGRAM
// ======================================================

async function startInteractiveCommand(
  userId,
  command,
  fileName = null
) {
  const session = await getOrCreateSession(userId);

  return runExclusive(session, async () => {
    if (!isSessionAvailable(session)) {
      throw new Error("Prolog session is not available.");
    }

    if (!session.domain) {
      throw new Error("No active domain selected.");
    }

    if (isInteractiveRunning(session)) {
      throw new Error(
        "An interactive Prolog program is already running."
      );
    }

    if (session.pendingCommand) {
      throw new Error(
        "Another Prolog command is currently running."
      );
    }

    if (!validateCommand(command)) {
      throw new Error(
        "Invalid interactive Prolog command."
      );
    }

    const goal = command.trim().replace(/\.\s*$/, "");

    if (!goal) {
      throw new Error(
        "Invalid interactive Prolog command."
      );
    }

    // Ако React подаде fileName, активираме точно този файл.
    // Това се случва преди изпълнението на start/0.
    if (fileName !== null && fileName !== undefined) {
      if (!validateFileName(fileName)) {
        throw new Error("Invalid Prolog filename.");
      }

      await activatePrologFile(session, fileName);
    }

    const marker = createMarker(
      "PROLOG_INTERACTIVE_END"
    );

    const commandId = crypto.randomUUID();

    const wrappedCommand =
      [
        `user:api_execute_interactive_atom(${toPrologAtom(goal)}),`,
        `format('${marker}~n').`
      ].join("\n") + "\n";

    // Изчистваме стария изход преди новата интерактивна команда.
    session.stdoutBuffer = "";
    session.stderrBuffer = "";

    const activeCommand = {
      commandId,
      command: goal,

      fileName: fileName || null,

      marker,

      status: "running",
      output: "",
      error: null,

      startedAt: Date.now(),
      finishedAt: null,

      timeout: null
    };

    session.activeCommand = activeCommand;
    session.lastUsed = Date.now();

    refreshInteractiveTimeout(session);

    console.log(
      `[PROLOG][${userId}] Starting interactive command: ${goal}`
    );

    if (fileName) {
      console.log(
        `[PROLOG][${userId}] Interactive file: ${fileName}`
      );
    }

    try {
      await new Promise((resolve, reject) => {
        session.prolog.stdin.write(
          wrappedCommand,
          "utf8",
          error => {
            if (error) {
              reject(error);
            } else {
              resolve();
            }
          }
        );
      });
    } catch (error) {
      clearInteractiveTimeout(session);

      activeCommand.status = "error";
      activeCommand.error = error.message;
      activeCommand.finishedAt = Date.now();

      throw error;
    }

    return {
      commandId,
      command: goal,
      fileName: fileName || null,
      status: "running"
    };
  });
}

// ======================================================
// SEND INPUT TO INTERACTIVE PROGRAM
// ======================================================

async function sendInteractiveInput(
  userId,
  commandId,
  input
) {
  const session = getSession(userId);

  if (!isSessionAvailable(session)) {
    throw new Error("Prolog session is not available.");
  }

  return runExclusive(session, async () => {
    if (!isSessionAvailable(session)) {
      throw new Error("Prolog session is not available.");
    }

    const active = session.activeCommand;

    if (
      !active ||
      active.commandId !== commandId
    ) {
      throw new Error("Interactive command not found.");
    }

    if (active.status !== "running") {
      throw new Error(
        "Interactive command is no longer running."
      );
    }

    const normalizedInput = normalizeInteractiveInput(input);

    console.log(
      `[PROLOG][${userId}] Interactive input: ${normalizedInput.trim()} ` +
        `(stdout=${session.stdoutBuffer.length}B, stderr=${session.stderrBuffer.length}B)`
    );

    await new Promise((resolve, reject) => {
      session.prolog.stdin.write(
        normalizedInput,
        "utf8",
        error => {
          if (error) {
            reject(error);
          } else {
            resolve();
          }
        }
      );
    });

    session.lastUsed = Date.now();

    refreshInteractiveTimeout(session);

    return {
      success: true,
      message: "Input sent."
    };
  });
}

// ======================================================
// CANCEL INTERACTIVE PROGRAM
// ======================================================

async function cancelInteractiveCommand(
  userId,
  commandId
) {
  const session = getSession(userId);

  if (!session) {
    throw new Error("Session not found.");
  }

  const active = session.activeCommand;

  if (
    !active ||
    active.commandId !== commandId
  ) {
    throw new Error("Interactive command not found.");
  }

  if (active.status !== "running") {
    throw new Error(
      "Interactive command is no longer running."
    );
  }

  clearInteractiveTimeout(session);

  active.status = "cancelled";
  active.finishedAt = Date.now();

  session.failed = true;
  session.ready = false;

  if (session.prolog && !session.prolog.killed) {
    session.prolog.kill("SIGKILL");
  }

  if (userSessions.get(userId) === session) {
    userSessions.delete(userId);
  }

  console.log(
    `[PROLOG][${userId}] Interactive command cancelled.`
  );

  return {
    success: true,
    message:
      "Interactive program cancelled. The Prolog session was closed."
  };
}

// ======================================================
// SUPABASE STORAGE HELPERS
// ======================================================

async function listPrologFiles(storageFolder) {
  if (!supabase) {
    throw new Error(
      "Supabase is not configured. Check SUPABASE_URL and SUPABASE_SECRET_KEY or SUPABASE_SERVICE_ROLE_KEY."
    );
  }

  const allFiles = [];

  const pageSize = 1000;
  let offset = 0;

  while (true) {
    const { data, error } = await supabase.storage
      .from(BUCKET)
      .list(storageFolder, {
        limit: pageSize,
        offset,
        sortBy: {
          column: "name",
          order: "asc"
        }
      });

    if (error) {
      throw new Error(
        `Cannot list '${storageFolder}' in bucket '${BUCKET}': ${error.message}`
      );
    }

    const page = data || [];

    allFiles.push(...page);

    if (page.length < pageSize) {
      break;
    }

    offset += pageSize;
  }

  return allFiles.filter(
    file =>
      file.name &&
      file.name.toLowerCase().endsWith(".pl")
  );
}

async function downloadPrologFile(
  storagePath,
  localPath
) {
  if (!supabase) {
    throw new Error(
      "Supabase client is not initialized."
    );
  }

  const { data, error } = await supabase.storage
    .from(BUCKET)
    .download(storagePath);

  if (error) {
    throw new Error(
      `Cannot download '${storagePath}': ${error.message}`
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
// LOAD DOMAIN INTO A TEMPORARY DIRECTORY
// ======================================================

async function loadDomain(domain, userId) {
  if (!validateDomain(domain)) {
    throw new Error("Invalid domain name.");
  }

  if (!validateUserId(userId)) {
    throw new Error("Invalid user ID.");
  }

  if (!supabase) {
    throw new Error(
      "Supabase is not configured. Check the Render environment variables."
    );
  }

  const domainDir = getUserRuntimeDir(
    userId,
    domain
  );

  const parentDir = path.dirname(domainDir);

  const stagingDir = path.join(
    parentDir,
    `${domain}.staging-${crypto.randomUUID()}`
  );

  console.log(
    `[DOMAIN][${userId}] Preparing domain: ${domain}`
  );

  console.log(
    `[DOMAIN][${userId}] Storage folder: ${BUCKET}/${domain}`
  );

  fs.mkdirSync(parentDir, { recursive: true });

  fs.rmSync(stagingDir, {
    recursive: true,
    force: true
  });

  fs.mkdirSync(stagingDir, { recursive: true });

  try {
    const files = await listPrologFiles(domain);

    console.log(
      `[DOMAIN][${userId}] Found ${files.length} Prolog files.`
    );

    if (files.length === 0) {
      throw new Error(
        `No .pl files found in Supabase folder '${domain}'.`
      );
    }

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

    for (const file of files) {
      const storagePath = `${domain}/${file.name}`;

      const localPath = path.join(
        stagingDir,
        file.name
      );

      await downloadPrologFile(
        storagePath,
        localPath
      );
    }

    const downloadedFiles = fs
      .readdirSync(stagingDir)
      .filter(file =>
        file.toLowerCase().endsWith(".pl")
      )
      .sort();

    if (downloadedFiles.length !== files.length) {
      throw new Error(
        `File count mismatch. Expected ${files.length}, downloaded ${downloadedFiles.length}.`
      );
    }

    console.log(
      `[DOMAIN][${userId}] Download completed: ${downloadedFiles.length} files.`
    );

    return {
      directory: domainDir,
      stagingDirectory: stagingDir,

      files: downloadedFiles,
      commonFiles: downloadedFiles,
      studentFiles: []
    };
  } catch (error) {
    fs.rmSync(stagingDir, {
      recursive: true,
      force: true
    });

    console.error(
      `[DOMAIN][${userId}] Download failed:`,
      error.message
    );

    throw error;
  }
}

// ======================================================
// SWITCH DOMAIN
// ======================================================

async function switchDomainForSession(
  session,
  domain,
  userId
) {
  const oldDomain = session.domain;
  const oldRuntimeDir = session.runtimeDir;

  const domainData = await loadDomain(
    domain,
    userId
  );

  const targetDir = domainData.directory;
  const stagingDir = domainData.stagingDirectory;

  const backupDir = path.join(
    path.dirname(targetDir),
    `${domain}.backup-${crypto.randomUUID()}`
  );

  let oldDirectoryMoved = false;
  let newDirectoryInstalled = false;

  const prologPath = targetDir.replace(/\\/g, "/");

  try {
    if (isInteractiveRunning(session)) {
      throw new Error(
        "Cannot change domain while an interactive program is running."
      );
    }

    if (oldDomain) {
      await executeProlog(
        session,
        "unload_all",
        10000
      );
    }

    if (fs.existsSync(targetDir)) {
      fs.renameSync(targetDir, backupDir);
      oldDirectoryMoved = true;
    }

    fs.renameSync(stagingDir, targetDir);
    newDirectoryInstalled = true;

    await executeProlog(
      session,
      `set_runtime_dir(${toPrologAtom(prologPath)})`,
      10000
    );

    const loadOutput = await executeProlog(
      session,
      "load_all",
      COMMAND_TIMEOUT
    );

    const failedLoad =
      !loadOutput ||
      loadOutput.includes("PROLOG_COMMAND_ERROR") ||
      /Failed:\s*[1-9]\d*\s+file/i.test(loadOutput) ||
      /(?:^|\n)\s*false\.\s*$/i.test(loadOutput);

    if (failedLoad) {
      throw new Error(
        `Prolog failed to load domain '${domain}'. Output: ${loadOutput}`
      );
    }

    session.domain = domain;
    session.runtimeDir = targetDir;

    session.lastUsed = Date.now();

    if (oldDirectoryMoved) {
      fs.rmSync(backupDir, {
        recursive: true,
        force: true
      });
    }

    console.log(
      `[DOMAIN][${userId}] Domain '${domain}' loaded successfully.`
    );

    return {
      loadOutput,
      domainData,
      prologPath
    };
  } catch (error) {
    console.error(
      `[DOMAIN][${userId}] Domain switch failed:`,
      error
    );

    try {
      if (isSessionAvailable(session)) {
        await executeProlog(
          session,
          "unload_all",
          5000
        );
      }

      if (
        newDirectoryInstalled &&
        fs.existsSync(targetDir)
      ) {
        fs.rmSync(targetDir, {
          recursive: true,
          force: true
        });
      }

      if (
        oldDirectoryMoved &&
        fs.existsSync(backupDir)
      ) {
        fs.renameSync(backupDir, targetDir);
      }

      if (
        oldDomain &&
        oldRuntimeDir &&
        fs.existsSync(oldRuntimeDir) &&
        isSessionAvailable(session)
      ) {
        const oldPath = oldRuntimeDir.replace(/\\/g, "/");

        await executeProlog(
          session,
          `set_runtime_dir(${toPrologAtom(oldPath)})`,
          5000
        );

        await executeProlog(
          session,
          "load_all",
          COMMAND_TIMEOUT
        );

        session.domain = oldDomain;
        session.runtimeDir = oldRuntimeDir;

        console.log(
          `[DOMAIN][${userId}] Previous domain '${oldDomain}' restored.`
        );
      } else {
        session.domain = null;
        session.runtimeDir = null;
      }
    } catch (restoreError) {
      session.domain = null;
      session.runtimeDir = null;

      console.error(
        `[DOMAIN][${userId}] Previous domain restoration failed:`,
        restoreError
      );
    }

    fs.rmSync(stagingDir, {
      recursive: true,
      force: true
    });

    throw error;
  }
}

// ======================================================
// END USER SESSION
// ======================================================

async function endUserSession(userId) {
  const session = userSessions.get(userId);

  if (!session) {
    return false;
  }

  const interactiveWasRunning =
    isInteractiveRunning(session);

  clearInteractiveTimeout(session);

  if (interactiveWasRunning) {
    session.activeCommand.status = "cancelled";
    session.activeCommand.finishedAt = Date.now();

    session.failed = true;
    session.ready = false;

    if (
      session.prolog &&
      !session.prolog.killed
    ) {
      session.prolog.kill("SIGKILL");
    }
  } else {
    try {
      await runExclusive(session, async () => {
        if (
          isSessionAvailable(session) &&
          !isInteractiveRunning(session)
        ) {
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

    if (
      session.prolog &&
      !session.prolog.killed &&
      !session.closed
    ) {
      session.prolog.kill();
    }
  }

  if (userSessions.get(userId) === session) {
    userSessions.delete(userId);
  }

  console.log(`[SESSION][${userId}] Ended.`);

  return true;
}

// ======================================================
// CLEANUP INACTIVE SESSIONS
// ======================================================

let cleanupRunning = false;

async function cleanupOldSessions() {
  if (cleanupRunning) {
    return;
  }

  cleanupRunning = true;

  try {
    const now = Date.now();

    for (const [userId, session] of userSessions.entries()) {
      if (isInteractiveRunning(session)) {
        continue;
      }

      if (now - session.lastUsed > SESSION_TIMEOUT) {
        console.log(
          `[CLEANUP] Inactive session: ${userId}`
        );

        await endUserSession(userId);
      }
    }
  } catch (error) {
    console.error("[CLEANUP] Error:", error);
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

    active: isSessionAvailable(session),
    interactive: isInteractiveRunning(session)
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
    if (!supabase) {
      throw new Error(
        "Supabase is not configured. Check SUPABASE_URL and SUPABASE_SECRET_KEY or SUPABASE_SERVICE_ROLE_KEY in Render."
      );
    }

    const session = await getOrCreateSession(userId);

    const result = await runExclusive(
      session,
      async () => {
        if (!isSessionAvailable(session)) {
          throw new Error(
            "Prolog process is not available."
          );
        }

        if (isInteractiveRunning(session)) {
          throw new Error(
            "Cannot change domain while an interactive program is running."
          );
        }

        session.lastUsed = Date.now();

        return switchDomainForSession(
          session,
          domain,
          userId
        );
      }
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
// API: EXECUTE NORMAL PROLOG COMMAND
// ======================================================

app.post("/prolog/command", async (req, res) => {
  const { command, userId } = req.body;

  if (!validateCommand(command)) {
    return res.status(400).json({
      success: false,
      error: "No valid Prolog command provided."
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
      error:
        "No active domain. Please select a domain first."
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
// API: START INTERACTIVE PROLOG PROGRAM
// ======================================================

app.post(
  "/prolog/interactive/start",
  async (req, res) => {
    const { command, userId, fileName } = req.body;

    if (!validateCommand(command)) {
      return res.status(400).json({
        success: false,
        error: "No valid Prolog command provided."
      });
    }

    if (!validateUserId(userId)) {
      return res.status(400).json({
        success: false,
        error: "Invalid or missing userId."
      });
    }

    // fileName е незадължителен за съвместимост
    // със стария React код.
    if (
      fileName !== undefined &&
      fileName !== null &&
      !validateFileName(fileName)
    ) {
      return res.status(400).json({
        success: false,
        error: "Invalid Prolog filename."
      });
    }

    try {
      const result = await startInteractiveCommand(
        userId,
        command,
        fileName || null
      );

      return res.json({
        success: true,
        ...result
      });
    } catch (error) {
      console.error(
        `[API][${userId}] Interactive start error:`,
        error
      );

      return res.status(500).json({
        success: false,
        error: error.message
      });
    }
  }
);

// ======================================================
// API: GET INTERACTIVE COMMAND OUTPUT / STATUS
// ======================================================

app.get(
  "/prolog/interactive/:commandId",
  (req, res) => {
    const { commandId } = req.params;
    const userId = req.query.userId;

    if (!validateUserId(userId)) {
      return res.status(400).json({
        success: false,
        error: "Invalid or missing userId."
      });
    }

    if (!validateCommandId(commandId)) {
      return res.status(400).json({
        success: false,
        error: "Invalid commandId."
      });
    }

    const session = getSession(userId);

    if (!session) {
      return res.status(404).json({
        success: false,
        error: "Prolog session not found."
      });
    }

    const active = session.activeCommand;

    if (
      !active ||
      active.commandId !== commandId
    ) {
      return res.status(404).json({
        success: false,
        error: "Interactive command not found."
      });
    }

    session.lastUsed = Date.now();

    return res.json({
      success: true,
      ...getInteractiveStatus(session)
    });
  }
);

// ======================================================
// API: SEND INPUT TO INTERACTIVE PROGRAM
// ======================================================

app.post(
  "/prolog/interactive/:commandId/input",
  async (req, res) => {
    const { commandId } = req.params;
    const { userId, input } = req.body;

    if (!validateUserId(userId)) {
      return res.status(400).json({
        success: false,
        error: "Invalid or missing userId."
      });
    }

    if (!validateCommandId(commandId)) {
      return res.status(400).json({
        success: false,
        error: "Invalid commandId."
      });
    }

    if (
      typeof input !== "string" ||
      !input.trim()
    ) {
      return res.status(400).json({
        success: false,
        error: "Input is required."
      });
    }

    try {
      const result = await sendInteractiveInput(
        userId,
        commandId,
        input
      );

      return res.json(result);
    } catch (error) {
      console.error(
        `[API][${userId}] Interactive input error:`,
        error
      );

      return res.status(400).json({
        success: false,
        error: error.message
      });
    }
  }
);

// ======================================================
// API: CANCEL INTERACTIVE PROGRAM
// ======================================================

app.post(
  "/prolog/interactive/:commandId/cancel",
  async (req, res) => {
    const { commandId } = req.params;
    const { userId } = req.body;

    if (!validateUserId(userId)) {
      return res.status(400).json({
        success: false,
        error: "Invalid or missing userId."
      });
    }

    if (!validateCommandId(commandId)) {
      return res.status(400).json({
        success: false,
        error: "Invalid commandId."
      });
    }

    try {
      const result = await cancelInteractiveCommand(
        userId,
        commandId
      );

      return res.json(result);
    } catch (error) {
      console.error(
        `[API][${userId}] Interactive cancel error:`,
        error
      );

      return res.status(400).json({
        success: false,
        error: error.message
      });
    }
  }
);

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
      active: isSessionAvailable(session),

      userId,
      domain: session.domain,

      lastUsed: new Date(
        session.lastUsed
      ).toISOString(),

      interactive: getInteractiveStatus(session)
    });
  }
);

// ======================================================
// API: DEBUG SESSION STATE
// ======================================================

app.get(
  "/prolog/debug/:userId",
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
        success: true,
        exists: false
      });
    }

    return res.json({
      success: true,
      exists: true,

      ready: session.ready,
      failed: session.failed,
      closed: session.closed,

      domain: session.domain,
      runtimeDir: session.runtimeDir,

      files: getDomainFiles(session.runtimeDir),

      stdoutLength: session.stdoutBuffer.length,
      stderrLength: session.stderrBuffer.length,

      stdoutTail: session.stdoutBuffer.slice(-1000),
      stderrTail: session.stderrBuffer.slice(-1000),

      pendingCommand: session.pendingCommand
        ? {
            marker: session.pendingCommand.marker
          }
        : null,

      activeCommand: session.activeCommand
        ? {
            commandId:
              session.activeCommand.commandId,

            command:
              session.activeCommand.command,

            fileName:
              session.activeCommand.fileName || null,

            status:
              session.activeCommand.status,

            outputLength:
              (session.activeCommand.output || "").length,

            output:
              (session.activeCommand.output || "").slice(-1000),

            error:
              session.activeCommand.error || null
          }
        : null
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
        configured: Boolean(supabase),
        urlConfigured: Boolean(SUPABASE_URL),
        keyConfigured: Boolean(SUPABASE_KEY),
        bucket: BUCKET
      },

      runtime: {
        exists: fs.existsSync(RUNTIME_ROOT),
        path: RUNTIME_ROOT,
        contents: runtimeContents
      },

      prolog: {
        executable: SWIPL_PATH,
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
    version: "2.8.0",
    encoding: "UTF-8",

    activeSessions: userSessions.size,

    endpoints: [
      "POST /prolog/init-session",
      "POST /prolog/end-session",
      "GET /prolog/list-sessions",
      "POST /prolog/select-domain",
      "POST /prolog/command",
      "POST /prolog/interactive/start",
      "GET /prolog/interactive/:commandId",
      "POST /prolog/interactive/:commandId/input",
      "POST /prolog/interactive/:commandId/cancel",
      "GET /prolog/user-status/:userId",
      "GET /prolog/debug/:userId",
      "GET /prolog/status",
      "GET /health"
    ]
  });
});

app.get("/health", (req, res) => {
  return res.json({
    success: true,
    status: "healthy",
    timestamp: new Date().toISOString()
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
  if (shuttingDown) {
    return;
  }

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

  server.close(() => {
    process.exit(0);
  });

  setTimeout(() => {
    process.exit(0);
  }, 5000).unref();
}

process.on("SIGTERM", () => shutdown("SIGTERM"));
process.on("SIGINT", () => shutdown("SIGINT"));

// ======================================================
// START SERVER
// ======================================================

const server = app.listen(PORT, HOST, () => {
  console.log("----------------------------------------");

  console.log(
    "[SERVER] Prolog API Server started."
  );

  console.log(`[SERVER] Host: ${HOST}`);
  console.log(`[SERVER] Port: ${PORT}`);
  console.log(`[SERVER] Runtime: ${RUNTIME_ROOT}`);
  console.log(`[SERVER] Prolog main: ${PROLOG_MAIN}`);

  console.log("[SERVER] UTF-8 enabled.");
  console.log("[SERVER] Per-user Prolog processes enabled.");
  console.log("[SERVER] Per-user domain isolation enabled.");
  console.log("[SERVER] Shared domain files enabled.");
  console.log("[SERVER] Staged domain loading enabled.");

  console.log("[SERVER] Interactive Prolog input enabled.");
  console.log("[SERVER] Interactive output polling enabled.");
  console.log("[SERVER] Serialized interactive input enabled.");

  console.log("[SERVER] Explicit Prolog file activation enabled.");
  console.log("[SERVER] Interactive file selection supported.");

  console.log(
    "[SERVER] Debug endpoint enabled: GET /prolog/debug/:userId"
  );

  console.log("----------------------------------------");
});

server.on("error", error => {
  console.error(
    "[SERVER] Listen error:",
    error
  );

  process.exit(1);
});

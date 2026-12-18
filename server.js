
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
const MAX_INPUT_SIZE = 10_000;

app.use(cors());
app.use(express.json({ limit: MAX_REQUEST_SIZE }));

// ======================================================
// ENVIRONMENT
// ======================================================

const SUPABASE_URL = process.env.SUPABASE_URL;

const SUPABASE_KEY =
  process.env.SUPABASE_SECRET_KEY ||
  process.env.SUPABASE_SERVICE_ROLE_KEY;

const supabaseConfigured = Boolean(
  SUPABASE_URL && SUPABASE_KEY
);

console.log("========================================");
console.log("[SERVER] Starting IDEAS Prolog API Server");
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
  console.error(
    `[CONFIG] Prolog main file not found: ${PROLOG_MAIN}`
  );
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

function validateInputMode(mode) {
  return (
    mode === undefined ||
    mode === "term" ||
    mode === "raw"
  );
}

// start/0 може да чака вход.
// Не трябва да се изпълнява през обикновения endpoint.

function isStartCommand(command) {
  const normalized = String(command || "")
    .trim()
    .replace(/\.\s*$/, "")
    .trim();

  return /^start$/i.test(normalized);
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

function toPrologAtom(value) {
  const escaped = String(value)
    .replace(/\\/g, "\\\\")
    .replace(/'/g, "\\'")
    .replace(/\n/g, "\\n")
    .replace(/\r/g, "\\r")
    .replace(/\t/g, "\\t");

  return `'${escaped}'`;
}

// ======================================================
// GENERAL HELPERS
// ======================================================

function processPrologOutput(output) {
  if (!output) return "";

  return String(output)
    .replace(/\r\n/g, "\n")
    .replace(/\r/g, "\n")
    .trim();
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
  return Boolean(
    session &&
    session.activeCommand &&
    session.activeCommand.status === "running"
  );
}

function killPrologProcess(session, signal = "SIGKILL") {
  if (!session || !session.prolog) {
    return;
  }

  try {
    if (
      !session.prolog.killed &&
      !session.closed
    ) {
      session.prolog.kill(signal);
    }
  } catch (error) {
    console.error(
      `[PROLOG][${session.userId}] Process termination error:`,
      error.message
    );
  }
}

function extractPrologError(output) {
  const normalized = processPrologOutput(output);

  if (!normalized.includes("PROLOG_COMMAND_ERROR")) {
    return null;
  }

  const lines = normalized
    .split("\n")
    .filter(line =>
      line.trim() &&
      !line.includes("PROLOG_COMMAND_ERROR")
    );

  return lines.length
    ? lines.join("\n")
    : "Prolog command execution failed.";
}

// Проверява дали в main.pl има избран активен файл.

async function ensureActiveTeachingFile(session) {
  const output = await executeProlog(
    session,
    "current_file",
    5000
  );

  if (
    !output ||
    /No active file/i.test(output)
  ) {
    throw new Error(
      "No active Prolog file selected. Select a file using consult_file('filename.pl') first."
    );
  }

  return output;
}

// ======================================================
// SESSION QUEUE
// ======================================================

function runExclusive(session, callback) {
  const operation = session.queue.then(
    callback,
    callback
  );

  session.queue = operation.catch(() => {});

  return operation;
}

// ======================================================
// OUTPUT BUFFER
// ======================================================

function appendOutput(session, chunk) {
  session.stdoutBuffer += chunk;

  if (session.stdoutBuffer.length > MAX_OUTPUT_SIZE) {
    session.stdoutBuffer =
      session.stdoutBuffer.slice(-MAX_OUTPUT_SIZE);
  }
}

function appendErrorOutput(session, chunk) {
  session.stderrBuffer += chunk;

  if (session.stderrBuffer.length > MAX_OUTPUT_SIZE) {
    session.stderrBuffer =
      session.stderrBuffer.slice(-MAX_OUTPUT_SIZE);
  }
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

    // Процесът се прекратява, защото произволен блокирал
    // Prolog goal не може безопасно да бъде прекъснат
    // и след това да се използва същата сесия.

    killPrologProcess(session, "SIGKILL");
  }, INTERACTIVE_TIMEOUT);

  active.timeout.unref?.();
}

// ======================================================
// PROLOG OUTPUT HANDLING
// ======================================================

function tryResolvePendingCommand(session) {
  // ----------------------------------------------------
  // NORMAL COMMAND
  // ----------------------------------------------------

  const pending = session.pendingCommand;

  if (pending) {
    const markerIndex = session.stdoutBuffer.indexOf(
      pending.marker
    );

    if (markerIndex !== -1) {
      const output = session.stdoutBuffer.slice(
        0,
        markerIndex
      );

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

      const normalized = processPrologOutput(combinedOutput);
      const prologError = extractPrologError(normalized);

      if (prologError) {
        pending.reject(new Error(prologError));
      } else {
        pending.resolve(normalized);
      }
    }

    return;
  }

  // ----------------------------------------------------
  // INTERACTIVE COMMAND
  // ----------------------------------------------------

  const active = session.activeCommand;

  if (!active || active.status !== "running") {
    return;
  }

  const markerIndex = session.stdoutBuffer.indexOf(
    active.marker
  );

  if (markerIndex === -1) {
    active.output = processPrologOutput(
      [
        session.stdoutBuffer,
        session.stderrBuffer
      ].filter(Boolean).join("\n")
    );

    return;
  }

  const output = session.stdoutBuffer.slice(
    0,
    markerIndex
  );

  session.stdoutBuffer = session.stdoutBuffer.slice(
    markerIndex + active.marker.length
  );

  clearInteractiveTimeout(session);

  const combinedOutput = processPrologOutput(
    [
      output,
      session.stderrBuffer
    ].filter(Boolean).join("\n")
  );

  session.stderrBuffer = "";

  const prologError = extractPrologError(combinedOutput);

  active.output = combinedOutput;
  active.finishedAt = Date.now();

  if (prologError) {
    active.status = "error";
    active.error = prologError;

    console.error(
      `[PROLOG][${session.userId}] Interactive command failed: ${prologError}`
    );
  } else {
    active.status = "completed";

    console.log(
      `[PROLOG][${session.userId}] Interactive command completed: ${active.command}`
    );
  }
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
    activeCommand: null,

    queue: Promise.resolve(),

    lastUsed: Date.now(),

    ready: false,
    failed: false,
    closed: false
  };

  prolog.stdout.setEncoding("utf8");
  prolog.stderr.setEncoding("utf8");

  // ----------------------------------------------------
  // STDOUT
  // ----------------------------------------------------

  prolog.stdout.on("data", chunk => {
    appendOutput(session, chunk);
    tryResolvePendingCommand(session);
  });

  // ----------------------------------------------------
  // STDERR
  // ----------------------------------------------------

  prolog.stderr.on("data", chunk => {
    appendErrorOutput(session, chunk);

    console.error(
      `[PROLOG STDERR][${userId}] ${chunk.trim()}`
    );

    tryResolvePendingCommand(session);
  });

  // ----------------------------------------------------
  // SPAWN
  // ----------------------------------------------------

  prolog.on("spawn", () => {
    session.ready = true;

    console.log(
      `[PROLOG][${userId}] Process started.`
    );
  });

  // ----------------------------------------------------
  // ERROR
  // ----------------------------------------------------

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

  // ----------------------------------------------------
  // EXIT
  // ----------------------------------------------------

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

  const marker =
    `__PROLOG_END_${crypto.randomUUID().replace(/-/g, "")}__`;

  const wrappedCommand = `
user:api_execute_atom(${toPrologAtom(goal)}),
format('${marker}~n').
`;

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

      // При timeout на обикновена заявка процесът може
      // да е блокирал вътре в Prolog. Не го използваме повторно.

      killPrologProcess(session, "SIGKILL");

      reject(
        new Error(
          `Prolog command timed out after ${timeout} ms. The session must be initialized again.`
        )
      );
    }, timeout);

    timeoutHandle.unref?.();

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

    try {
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
    } catch (error) {
      clearTimeout(timeoutHandle);

      if (session.pendingCommand?.marker === marker) {
        session.pendingCommand = null;
      }

      reject(error);
    }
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
    killPrologProcess(existingSession, "SIGKILL");
    userSessions.delete(userId);
  }

  const creation = (async () => {
    let session = null;

    try {
      session = createPrologProcess(userId);

      const startTime = Date.now();

      while (!session.ready) {
        if (session.failed || session.closed) {
          throw new Error(
            "Unable to start SWI-Prolog process."
          );
        }

        if (Date.now() - startTime > STARTUP_TIMEOUT) {
          throw new Error(
            "SWI-Prolog startup timeout."
          );
        }

        await delay(50);
      }

      await executeProlog(
        session,
        `init_session(${toPrologAtom(userId)})`,
        STARTUP_TIMEOUT
      );

      if (!isSessionAvailable(session)) {
        throw new Error(
          "Prolog process stopped during initialization."
        );
      }

      session.lastUsed = Date.now();

      userSessions.set(userId, session);

      console.log(
        `[SESSION][${userId}] Initialized successfully.`
      );

      return session;
    } catch (error) {
      console.error(
        `[SESSION][${userId}] Creation failed:`,
        error
      );

      if (session) {
        clearInteractiveTimeout(session);
        killPrologProcess(session, "SIGKILL");
      }

      if (userSessions.get(userId) === session) {
        userSessions.delete(userId);
      }

      throw error;
    }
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
    if (!isSessionAvailable(session)) {
      throw new Error("Prolog session is not available.");
    }

    if (isInteractiveRunning(session)) {
      throw new Error(
        "An interactive program is waiting for input. Complete or cancel it first."
      );
    }

    session.lastUsed = Date.now();

    return executeProlog(
      session,
      command,
      timeout
    );
  });
}

// ======================================================
// INTERACTIVE COMMAND HELPERS
// ======================================================

// term:
//   read/1, read_term/3 and other term-based input.
//
// raw:
//   get_char/1, get_code/1 and character-based input.

function normalizeInteractiveInput(value, mode = "term") {
  if (typeof value !== "string") {
    throw new Error("Input must be a string.");
  }

  if (value.length > MAX_INPUT_SIZE) {
    throw new Error("Input is too long.");
  }

  if (!value.length) {
    throw new Error("Input cannot be empty.");
  }

  if (mode === "raw") {
    // Запазва точно подадените символи.
    // Не добавя точка или нов ред.
    return value;
  }

  let input = value.trim();

  if (!input) {
    throw new Error("Input cannot be empty.");
  }

  if (!input.endsWith(".")) {
    input += ".";
  }

  return input + "\n";
}

function getInteractiveStatus(session) {
  const active = session.activeCommand;

  if (!active) {
    return {
      active: false,
      status: "idle"
    };
  }

  if (active.status === "running") {
    active.output = processPrologOutput(
      [
        session.stdoutBuffer,
        session.stderrBuffer
      ].filter(Boolean).join("\n")
    );
  }

  return {
    active: active.status === "running",
    commandId: active.commandId,
    command: active.command,
    status: active.status,
    output: active.output || "",
    error: active.error || null,
    startedAt: active.startedAt,
    finishedAt: active.finishedAt || null
  };
}

// ======================================================
// START INTERACTIVE PROLOG PROGRAM
// ======================================================

async function startInteractiveCommand(
  userId,
  command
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
      throw new Error("Invalid interactive Prolog command.");
    }

    const cleanCommand = command.trim();
    const goal = cleanCommand.replace(/\.\s*$/, "");

    if (!goal) {
      throw new Error("Invalid interactive Prolog command.");
    }

    // Не допускаме start да бъде изпълнен преди избиране
    // на конкретен файл чрез consult_file/1.

    await ensureActiveTeachingFile(session);

    const marker =
      `__PROLOG_INTERACTIVE_END_${crypto.randomUUID().replace(/-/g, "")}__`;

    const commandId = crypto.randomUUID();

    const wrappedCommand = `
user:api_execute_interactive_atom(${toPrologAtom(goal)}),
format('${marker}~n').
`;

    session.stdoutBuffer = "";
    session.stderrBuffer = "";

    const activeCommand = {
      commandId,
      command: goal,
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

    try {
      session.prolog.stdin.write(
        wrappedCommand,
        "utf8",
        error => {
          if (
            error &&
            session.activeCommand === activeCommand
          ) {
            clearInteractiveTimeout(session);

            activeCommand.status = "error";
            activeCommand.error = error.message;
            activeCommand.finishedAt = Date.now();
          }
        }
      );
    } catch (error) {
      clearInteractiveTimeout(session);
      session.activeCommand = null;
      throw error;
    }

    return {
      commandId,
      command: goal,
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
  input,
  mode = "term"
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

    if (!active || active.commandId !== commandId) {
      throw new Error("Interactive command not found.");
    }

    if (active.status !== "running") {
      throw new Error(
        "Interactive command is no longer running."
      );
    }

    if (!validateInputMode(mode)) {
      throw new Error(
        "Invalid input mode. Use 'term' or 'raw'."
      );
    }

    const normalizedInput = normalizeInteractiveInput(
      input,
      mode || "term"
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
      message: "Input sent.",
      mode: mode || "term"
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

  return runExclusive(session, async () => {
    const active = session.activeCommand;

    if (!active || active.commandId !== commandId) {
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

    // Произволен интерактивен Prolog goal не може
    // безопасно да бъде прекъснат във всички случаи.
    // След cancel процесът трябва да се стартира отново.

    killPrologProcess(session, "SIGKILL");

    if (userSessions.get(userId) === session) {
      userSessions.delete(userId);
    }

    console.log(
      `[PROLOG][${userId}] Interactive command cancelled.`
    );

    return {
      success: true,
      message:
        "Interactive program cancelled. The Prolog session was closed and must be initialized again."
    };
  });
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
    const { data, error } = await supabase
      .storage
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

  return allFiles.filter(file =>
    file.name &&
    file.name.toLowerCase().endsWith(".pl")
  );
}

async function downloadPrologFile(
  storagePath,
  localPath
) {
  if (!supabase) {
    throw new Error("Supabase client is not initialized.");
  }

  const { data, error } = await supabase
    .storage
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

  const domainDir = getUserRuntimeDir(userId, domain);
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

  fs.mkdirSync(stagingDir, {
    recursive: true
  });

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
  if (isInteractiveRunning(session)) {
    throw new Error(
      "Cannot change domain while an interactive program is running."
    );
  }

  if (session.pendingCommand) {
    throw new Error(
      "Cannot change domain while another Prolog command is running."
    );
  }

  const oldDomain = session.domain;
  const oldRuntimeDir = session.runtimeDir;

  const domainData = await loadDomain(domain, userId);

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

    // set_runtime_dir/1 в main.pl също извиква unload_all.
    // След тази команда все още няма активен файл.

    await executeProlog(
      session,
      `set_runtime_dir(${toPrologAtom(prologPath)})`,
      10000
    );

    // Зарежда всички файлове в отделни модули.
    // load_all НЕ активира нито един файл.

    const loadOutput = await executeProlog(
      session,
      "load_all",
      COMMAND_TIMEOUT
    );

    const failedLoad =
      !loadOutput ||
      /Failed:\s*[1-9]\d*\s+file/i.test(loadOutput) ||
      /PROLOG_COMMAND_ERROR/.test(loadOutput);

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

        // Възстановяваме домейна, но не избираме
        // автоматично предишния файл. Потребителят
        // трябва отново да го избере чрез consult_file/1.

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

    killPrologProcess(session, "SIGKILL");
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

    killPrologProcess(session);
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
          throw new Error("Prolog process is not available.");
        }

        if (isInteractiveRunning(session)) {
          throw new Error(
            "Cannot change domain while an interactive program is running."
          );
        }

        if (session.pendingCommand) {
          throw new Error(
            "Another Prolog command is currently running."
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
      error: "No active domain. Please select a domain first."
    });
  }

  // start/0 може да изисква потребителски вход.
  // Не го изпълняваме чрез api_execute_atom/1,
  // защото той използва findall/3.

  if (isStartCommand(command)) {
    return res.status(400).json({
      success: false,
      error:
        "The start/0 predicate must be executed through /prolog/interactive/start. It may require interactive input."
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

app.post("/prolog/interactive/start", async (req, res) => {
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

  try {
    const result = await startInteractiveCommand(
      userId,
      command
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
});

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

    const session = getSession(userId);

    if (!session) {
      return res.status(404).json({
        success: false,
        error: "Prolog session not found."
      });
    }

    const active = session.activeCommand;

    if (!active || active.commandId !== commandId) {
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

    const {
      userId,
      input,
      mode = "term"
    } = req.body;

    if (!validateUserId(userId)) {
      return res.status(400).json({
        success: false,
        error: "Invalid or missing userId."
      });
    }

    if (typeof input !== "string" || !input.length) {
      return res.status(400).json({
        success: false,
        error: "Input is required."
      });
    }

    if (!validateInputMode(mode)) {
      return res.status(400).json({
        success: false,
        error: "Invalid input mode. Use 'term' or 'raw'."
      });
    }

    try {
      const result = await sendInteractiveInput(
        userId,
        commandId,
        input,
        mode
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
    service: "IDEAS Prolog API Server",
    status: "running",
    version: "2.7.0",
    encoding: "UTF-8",
    activeSessions: userSessions.size,

    architecture: {
      processPerUser: true,
      modulePerFile: true,
      oneActiveFileAtATime: true,
      loadAllActivatesNoFile: true,
      interactiveInput: true
    },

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
  console.log("[SERVER] IDEAS Prolog API Server started.");
  console.log(`[SERVER] Host: ${HOST}`);
  console.log(`[SERVER] Port: ${PORT}`);
  console.log(`[SERVER] Runtime: ${RUNTIME_ROOT}`);
  console.log(`[SERVER] Prolog main: ${PROLOG_MAIN}`);
  console.log("[SERVER] UTF-8 enabled.");
  console.log("[SERVER] Per-user Prolog processes enabled.");
  console.log("[SERVER] Per-file Prolog modules enabled.");
  console.log("[SERVER] One active teaching file at a time.");
  console.log("[SERVER] Domain files loaded independently.");
  console.log("[SERVER] Domain staging enabled.");
  console.log("[SERVER] Interactive Prolog input enabled.");
  console.log("[SERVER] Interactive output polling enabled.");
  console.log("[SERVER] Term and raw input modes enabled.");
  console.log("[SERVER] Active file validation enabled.");
  console.log("[SERVER] Prolog error propagation enabled.");
  console.log("----------------------------------------");
});

server.on("error", error => {
  console.error(
    "[SERVER] Listen error:",
    error
  );

  process.exit(1);
});

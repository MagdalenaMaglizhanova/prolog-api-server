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
const MAX_INTERACTIVE_INPUT = 10_000;

app.use(cors());
app.use(express.json({ limit: MAX_REQUEST_SIZE }));

const SUPABASE_URL = process.env.SUPABASE_URL;
const SUPABASE_KEY =
  process.env.SUPABASE_SECRET_KEY ||
  process.env.SUPABASE_SERVICE_ROLE_KEY;

const supabaseConfigured = Boolean(SUPABASE_URL && SUPABASE_KEY);
const supabase = supabaseConfigured
  ? createClient(SUPABASE_URL, SUPABASE_KEY, {
      auth: { persistSession: false, autoRefreshToken: false },
      realtime: { transport: WebSocket }
    })
  : null;

const RUNTIME_ROOT = path.join(__dirname, "runtime");
fs.mkdirSync(RUNTIME_ROOT, { recursive: true });

const userSessions = new Map();
const sessionCreations = new Map();
const sessionClosures = new Map();

console.log("========================================");
console.log("[SERVER] Starting Prolog API Server");
console.log("[SERVER] Node:", process.version);
console.log("[SERVER] PORT:", PORT);
console.log("[SERVER] SWI-Prolog:", SWIPL_PATH);
console.log("[SERVER] Supabase configured:", supabaseConfigured);
console.log("[SERVER] Prolog main:", PROLOG_MAIN);
console.log("========================================");

if (!SUPABASE_URL) console.error("[CONFIG] Missing SUPABASE_URL.");
if (!SUPABASE_KEY) console.error("[CONFIG] Missing Supabase service key.");
if (!fs.existsSync(PROLOG_MAIN)) {
  console.error(`[CONFIG] Prolog main file not found: ${PROLOG_MAIN}`);
}

function validateUserId(value) {
  return typeof value === "string" &&
    value.length > 0 &&
    value.length <= 128 &&
    /^[a-zA-Z0-9_-]+$/.test(value);
}

function validateDomain(value) {
  return typeof value === "string" &&
    value.length > 0 &&
    value.length <= 80 &&
    /^[a-zA-Z0-9_-]+$/.test(value);
}

function validateFileName(value) {
  return typeof value === "string" &&
    value.length > 0 &&
    value.length <= 255 &&
    path.basename(value) === value &&
    /^[a-zA-Z0-9_.-]+\.pl$/i.test(value);
}

function validateCommand(value) {
  return typeof value === "string" &&
    value.trim().length > 0 &&
    value.length <= MAX_COMMAND_SIZE;
}

function getUserRuntimeId(userId) {
  return crypto.createHash("sha256").update(userId).digest("hex").slice(0, 24);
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

function processPrologOutput(output) {
  if (!output) return "";
  return String(output).replace(/\r\n/g, "\n").replace(/\r/g, "\n").trim();
}

function delay(ms) {
  return new Promise(resolve => setTimeout(resolve, ms));
}

function getSession(userId) {
  return userSessions.get(userId) || null;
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

function runExclusive(session, callback) {
  const operation = session.queue.then(callback, callback);
  session.queue = operation.catch(() => {});
  return operation;
}

function appendBounded(current, chunk) {
  const next = current + chunk;
  return next.length > MAX_OUTPUT_SIZE ? next.slice(-MAX_OUTPUT_SIZE) : next;
}

function clearInteractiveTimeout(session) {
  if (session.activeCommand?.timeout) {
    clearTimeout(session.activeCommand.timeout);
    session.activeCommand.timeout = null;
  }
}

function refreshInteractiveTimeout(session) {
  const active = session.activeCommand;
  if (!active || active.status !== "running") return;

  clearInteractiveTimeout(session);
  active.timeout = setTimeout(() => {
    if (session.activeCommand !== active || active.status !== "running") return;

    active.status = "error";
    active.error = "Interactive Prolog program timed out.";
    active.finishedAt = Date.now();
    session.failed = true;
    session.ready = false;

    console.error(`[PROLOG][${session.userId}] Interactive timeout.`);
    if (session.prolog && !session.prolog.killed) {
      session.prolog.kill("SIGKILL");
    }
  }, INTERACTIVE_TIMEOUT);
}

function rejectPending(session, error) {
  if (session.pendingCommand) {
    clearTimeout(session.pendingCommand.timeout);
    const pending = session.pendingCommand;
    session.pendingCommand = null;
    pending.reject(error);
  }
  if (session.activeCommand?.status === "running") {
    clearInteractiveTimeout(session);
    session.activeCommand.status = "error";
    session.activeCommand.error = error.message;
    session.activeCommand.finishedAt = Date.now();
  }
}

function tryResolvePendingCommand(session) {
  const pending = session.pendingCommand;
  if (pending) {
    const index = session.stdoutBuffer.indexOf(pending.marker);
    if (index < 0) return;

    const output = session.stdoutBuffer.slice(0, index);
    session.stdoutBuffer = session.stdoutBuffer.slice(index + pending.marker.length);
    clearTimeout(pending.timeout);
    session.pendingCommand = null;

    const combined = [
      output,
      pending.includeStderr ? session.stderrBuffer : ""
    ].filter(Boolean).join("\n");

    if (pending.includeStderr) session.stderrBuffer = "";
    pending.resolve(processPrologOutput(combined));
    return;
  }

  const active = session.activeCommand;
  if (!active || active.status !== "running") return;

  const index = session.stdoutBuffer.indexOf(active.marker);
  if (index < 0) {
    active.output = processPrologOutput(
      [session.stdoutBuffer, session.stderrBuffer].filter(Boolean).join("\n")
    );
    return;
  }

  const output = session.stdoutBuffer.slice(0, index);
  session.stdoutBuffer = session.stdoutBuffer.slice(index + active.marker.length);
  clearInteractiveTimeout(session);

  active.output = processPrologOutput(
    [output, session.stderrBuffer].filter(Boolean).join("\n")
  );
  session.stderrBuffer = "";
  active.status = "completed";
  active.finishedAt = Date.now();

  console.log(`[PROLOG][${session.userId}] Interactive command completed.`);
}

function createPrologProcess(userId) {
  if (!fs.existsSync(PROLOG_MAIN)) {
    throw new Error(`Prolog main file does not exist: ${PROLOG_MAIN}`);
  }

  console.log(`[PROLOG][${userId}] Starting process.`);
  const prolog = spawn(SWIPL_PATH, ["-q", "-s", PROLOG_MAIN], {
    stdio: ["pipe", "pipe", "pipe"],
    env: { ...process.env, LANG: "en_US.UTF-8", LC_ALL: "en_US.UTF-8" }
  });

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
    session.stdoutBuffer = appendBounded(session.stdoutBuffer, chunk);
    tryResolvePendingCommand(session);
  });

  prolog.stderr.on("data", chunk => {
    session.stderrBuffer = appendBounded(session.stderrBuffer, chunk);
    console.error(`[PROLOG STDERR][${userId}] ${String(chunk).trim()}`);
    tryResolvePendingCommand(session);
  });

  prolog.on("spawn", () => {
    session.ready = true;
    console.log(`[PROLOG][${userId}] Process started.`);
  });

  prolog.on("error", error => {
    session.failed = true;
    session.ready = false;
    rejectPending(session, error);
    console.error(`[PROLOG][${userId}] Process error:`, error);
    if (userSessions.get(userId) === session) userSessions.delete(userId);
  });

  prolog.on("exit", (code, signal) => {
    session.closed = true;
    session.failed = true;
    session.ready = false;
    rejectPending(session, new Error("Prolog process terminated unexpectedly."));
    console.log(`[PROLOG][${userId}] Process exited. code=${code} signal=${signal}`);
    if (userSessions.get(userId) === session) userSessions.delete(userId);
  });

  return session;
}

async function executeProlog(session, command, timeout = COMMAND_TIMEOUT) {
  if (!isSessionAvailable(session)) throw new Error("Prolog session is not available.");
  if (session.activeCommand?.status === "running") {
    throw new Error("An interactive Prolog program is currently running. Finish or cancel it first.");
  }
  if (session.pendingCommand) throw new Error("Another Prolog command is already running.");

  const cleanCommand = String(command || "").trim();
  if (!cleanCommand) throw new Error("Empty Prolog command.");
  if (cleanCommand.length > MAX_COMMAND_SIZE) throw new Error("Prolog command is too long.");

  const goal = cleanCommand.replace(/\.\s*$/, "");
  if (!goal) throw new Error("Invalid Prolog command.");

  const marker = `__PROLOG_END_${crypto.randomUUID().replace(/-/g, "")}__`;

  // ВАЖНО: изпращаме директива (:- ... .), а не top-level заявка.
  // Така SWI-Prolog няма да отпечата автоматично bindings след маркера.
  const wrappedCommand = `
:- catch(
  (
    read_term_from_atom(
      ${toPrologAtom(goal)},
      Goal,
      [variable_names(Names)]
    ),
    functor(Goal, Name, Arity),
    (
      user:system_command(Name/Arity)
      ->
        (
          once(user:execute_query(Goal))
          ->
            writeln('true.')
          ;
            writeln('false.')
        )
      ;
        (
          findall(Names, user:execute_query(Goal), Solutions),
          (
            Solutions = []
            ->
              writeln('false.')
            ;
              (
                Names = []
                ->
                  writeln('true.')
                ;
                  (
                    write('Solutions: '),
                    write_term(
                      Solutions,
                      [quoted(true), portray(true), numbervars(true)]
                    ),
                    nl
                  )
              )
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
format('${marker}~n').
`;

  return new Promise((resolve, reject) => {
    const timeoutHandle = setTimeout(() => {
      if (session.pendingCommand?.marker !== marker) return;
      session.pendingCommand = null;
      session.failed = true;
      session.ready = false;
      console.error(`[PROLOG][${session.userId}] Command timeout: ${goal}`);
      if (session.prolog && !session.prolog.killed) session.prolog.kill("SIGKILL");
      reject(new Error(`Prolog command timed out after ${timeout} ms.`));
    }, timeout);

    session.pendingCommand = {
      marker,
      resolve,
      reject,
      timeout: timeoutHandle,
      includeStderr: true
    };
    session.lastUsed = Date.now();

    console.log(`[PROLOG][${session.userId}] Executing: ${goal}`);
    session.prolog.stdin.write(wrappedCommand, "utf8", error => {
      if (error && session.pendingCommand?.marker === marker) {
        clearTimeout(timeoutHandle);
        session.pendingCommand = null;
        reject(error);
      }
    });
  });
}

async function getOrCreateSession(userId) {
  if (!validateUserId(userId)) throw new Error("Invalid user ID.");

  const existingCreation = sessionCreations.get(userId);
  if (existingCreation) return existingCreation;

  const existing = getSession(userId);
  if (isSessionAvailable(existing)) return existing;

  if (existing) {
    clearInteractiveTimeout(existing);
    if (existing.prolog && !existing.prolog.killed) existing.prolog.kill("SIGKILL");
    if (userSessions.get(userId) === existing) userSessions.delete(userId);
  }

  const creation = (async () => {
    const session = createPrologProcess(userId);
    // Поставяме процеса в map веднага, така че всички операции да виждат
    // една и съща сесия по време на инициализация.
    userSessions.set(userId, session);

    const startedAt = Date.now();
    while (!session.ready) {
      if (session.failed || session.closed) throw new Error("Unable to start SWI-Prolog process.");
      if (Date.now() - startedAt > STARTUP_TIMEOUT) {
        session.failed = true;
        session.ready = false;
        session.prolog.kill("SIGKILL");
        throw new Error("SWI-Prolog startup timeout.");
      }
      await delay(50);
    }

    await executeProlog(session, `init_session(${toPrologAtom(userId)})`, STARTUP_TIMEOUT);
    session.lastUsed = Date.now();
    console.log(`[SESSION][${userId}] Initialized successfully.`);
    return session;
  })();

  sessionCreations.set(userId, creation);
  try {
    return await creation;
  } catch (error) {
    const failed = getSession(userId);
    if (failed && failed.userId === userId) {
      if (failed.prolog && !failed.prolog.killed) failed.prolog.kill("SIGKILL");
      if (userSessions.get(userId) === failed) userSessions.delete(userId);
    }
    console.error(`[SESSION][${userId}] Creation failed:`, error);
    throw error;
  } finally {
    if (sessionCreations.get(userId) === creation) sessionCreations.delete(userId);
  }
}

async function sendToProlog(userId, command, timeout = COMMAND_TIMEOUT) {
  const session = await getOrCreateSession(userId);
  return runExclusive(session, async () => {
    if (!isSessionAvailable(session)) throw new Error("Prolog session is not available.");
    if (session.activeCommand?.status === "running") {
      throw new Error("An interactive program is waiting for input. Complete or cancel it first.");
    }
    session.lastUsed = Date.now();
    return executeProlog(session, command, timeout);
  });
}

function normalizeInteractiveInput(value) {
  let input = String(value ?? "").trim();
  if (!input) throw new Error("Input cannot be empty.");
  if (input.length > MAX_INTERACTIVE_INPUT) throw new Error("Input is too long.");
  if (!/\.\s*$/.test(input)) input += ".";
  return input + "\n";
}

function getInteractiveStatus(session) {
  const active = session.activeCommand;
  if (!active) return { active: false, status: "idle" };

  if (active.status === "running") {
    active.output = processPrologOutput(
      [session.stdoutBuffer, session.stderrBuffer].filter(Boolean).join("\n")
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

async function startInteractiveCommand(userId, command) {
  const session = await getOrCreateSession(userId);
  return runExclusive(session, async () => {
    if (!isSessionAvailable(session)) throw new Error("Prolog session is not available.");
    if (!session.domain) throw new Error("No active domain selected.");
    if (session.activeCommand?.status === "running") {
      throw new Error("An interactive Prolog program is already running.");
    }
    if (session.pendingCommand) throw new Error("Another Prolog command is currently running.");
    if (!validateCommand(command)) throw new Error("Invalid interactive Prolog command.");

    const goal = command.trim().replace(/\.\s*$/, "");
    const marker = `__PROLOG_INTERACTIVE_END_${crypto.randomUUID().replace(/-/g, "")}__`;
    const commandId = crypto.randomUUID();

    // Интерактивните заявки не използват findall/3, за да може read/1
    // да получава данни от stdin. И тук изпращаме директива.
    const wrappedCommand = `
:- catch(
  (
    read_term_from_atom(
      ${toPrologAtom(goal)},
      Goal,
      [variable_names(_Names)]
    ),
    (
      user:execute_query(Goal)
      ->
        true
      ;
        writeln('false.')
    )
  ),
  Error,
  (
    print_message(error, Error),
    writeln('PROLOG_COMMAND_ERROR')
  )
),
format('${marker}~n').
`;

    session.stdoutBuffer = "";
    session.stderrBuffer = "";

    const active = {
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

    session.activeCommand = active;
    session.lastUsed = Date.now();
    refreshInteractiveTimeout(session);

    try {
      session.prolog.stdin.write(wrappedCommand, "utf8", error => {
        if (error && session.activeCommand === active) {
          clearInteractiveTimeout(session);
          active.status = "error";
          active.error = error.message;
          active.finishedAt = Date.now();
        }
      });
    } catch (error) {
      clearInteractiveTimeout(session);
      session.activeCommand = null;
      throw error;
    }

    return { commandId, command: goal, status: "running" };
  });
}

async function sendInteractiveInput(userId, commandId, input) {
  const session = getSession(userId);
  if (!isSessionAvailable(session)) throw new Error("Prolog session is not available.");

  return runExclusive(session, async () => {
    const active = session.activeCommand;
    if (!active || active.commandId !== commandId) throw new Error("Interactive command not found.");
    if (active.status !== "running") throw new Error("Interactive command is no longer running.");

    const normalized = normalizeInteractiveInput(input);
    await new Promise((resolve, reject) => {
      session.prolog.stdin.write(normalized, "utf8", error => error ? reject(error) : resolve());
    });
    session.lastUsed = Date.now();
    refreshInteractiveTimeout(session);
    return { success: true, message: "Input sent." };
  });
}

async function cancelInteractiveCommand(userId, commandId) {
  const session = getSession(userId);
  if (!session) throw new Error("Session not found.");

  return runExclusive(session, async () => {
    const active = session.activeCommand;
    if (!active || active.commandId !== commandId) throw new Error("Interactive command not found.");
    if (active.status !== "running") throw new Error("Interactive command is no longer running.");

    clearInteractiveTimeout(session);
    active.status = "cancelled";
    active.finishedAt = Date.now();
    session.failed = true;
    session.ready = false;
    if (session.prolog && !session.prolog.killed) session.prolog.kill("SIGKILL");
    if (userSessions.get(userId) === session) userSessions.delete(userId);

    return {
      success: true,
      message: "Interactive program cancelled. The Prolog session was closed."
    };
  });
}

async function listPrologFiles(storageFolder) {
  if (!supabase) {
    throw new Error("Supabase is not configured. Check SUPABASE_URL and SUPABASE_SECRET_KEY or SUPABASE_SERVICE_ROLE_KEY.");
  }

  const allFiles = [];
  const pageSize = 1000;
  let offset = 0;

  while (true) {
    const { data, error } = await supabase.storage.from(BUCKET).list(storageFolder, {
      limit: pageSize,
      offset,
      sortBy: { column: "name", order: "asc" }
    });
    if (error) throw new Error(`Cannot list '${storageFolder}' in bucket '${BUCKET}': ${error.message}`);

    const page = data || [];
    allFiles.push(...page);
    if (page.length < pageSize) break;
    offset += pageSize;
  }

  return allFiles.filter(file =>
    file.name &&
    file.name.toLowerCase().endsWith(".pl") &&
    file.id
  );
}

async function downloadPrologFile(storagePath, localPath) {
  if (!supabase) throw new Error("Supabase client is not initialized.");

  const { data, error } = await supabase.storage.from(BUCKET).download(storagePath);
  if (error) throw new Error(`Cannot download '${storagePath}': ${error.message}`);
  if (!data) throw new Error(`Empty file received: ${storagePath}`);

  const buffer = Buffer.from(await data.arrayBuffer());
  fs.writeFileSync(localPath, buffer);
  console.log(`[DOWNLOAD] ${storagePath} (${buffer.length} bytes)`);
}

async function loadDomain(domain, userId) {
  if (!validateDomain(domain)) throw new Error("Invalid domain name.");
  if (!validateUserId(userId)) throw new Error("Invalid user ID.");
  if (!supabase) throw new Error("Supabase is not configured. Check Render environment variables.");

  const domainDir = getUserRuntimeDir(userId, domain);
  const parentDir = path.dirname(domainDir);
  const stagingDir = path.join(parentDir, `${domain}.staging-${crypto.randomUUID()}`);

  fs.mkdirSync(parentDir, { recursive: true });
  fs.rmSync(stagingDir, { recursive: true, force: true });
  fs.mkdirSync(stagingDir, { recursive: true });

  try {
    const files = await listPrologFiles(domain);
    if (files.length === 0) throw new Error(`No .pl files found in Supabase folder '${domain}'.`);

    const names = new Set();
    for (const file of files) {
      if (!validateFileName(file.name)) throw new Error(`Invalid Prolog filename: ${file.name}`);
      if (names.has(file.name)) throw new Error(`Duplicate filename: ${file.name}`);
      names.add(file.name);
    }

    for (const file of files) {
      await downloadPrologFile(`${domain}/${file.name}`, path.join(stagingDir, file.name));
    }

    const downloaded = fs.readdirSync(stagingDir)
      .filter(name => name.toLowerCase().endsWith(".pl"))
      .sort();

    if (downloaded.length !== files.length) {
      throw new Error(`File count mismatch. Expected ${files.length}, downloaded ${downloaded.length}.`);
    }

    return {
      directory: domainDir,
      stagingDirectory: stagingDir,
      files: downloaded,
      commonFiles: downloaded,
      studentFiles: []
    };
  } catch (error) {
    fs.rmSync(stagingDir, { recursive: true, force: true });
    console.error(`[DOMAIN][${userId}] Download failed:`, error.message);
    throw error;
  }
}

async function switchDomainForSession(session, domain, userId) {
  const oldDomain = session.domain;
  const oldRuntimeDir = session.runtimeDir;
  const domainData = await loadDomain(domain, userId);
  const targetDir = domainData.directory;
  const stagingDir = domainData.stagingDirectory;
  const backupDir = path.join(path.dirname(targetDir), `${domain}.backup-${crypto.randomUUID()}`);

  let oldDirectoryMoved = false;
  let newDirectoryInstalled = false;

  try {
    if (session.activeCommand?.status === "running") {
      throw new Error("Cannot change domain while an interactive program is running.");
    }

    if (oldDomain) await executeProlog(session, "unload_all", 10000);

    if (fs.existsSync(targetDir)) {
      fs.renameSync(targetDir, backupDir);
      oldDirectoryMoved = true;
    }

    fs.renameSync(stagingDir, targetDir);
    newDirectoryInstalled = true;

    const prologPath = targetDir.replace(/\\/g, "/");
    await executeProlog(session, `set_runtime_dir(${toPrologAtom(prologPath)})`, 10000);

    const loadOutput = await executeProlog(session, "load_all", COMMAND_TIMEOUT);
    const failedLoad =
      !loadOutput ||
      loadOutput.includes("PROLOG_COMMAND_ERROR") ||
      /Failed:\s*[1-9]\d*\s+file/i.test(loadOutput) ||
      /(?:^|\n)\s*false\.\s*$/i.test(loadOutput);

    if (failedLoad) {
      throw new Error(`Prolog failed to load domain '${domain}'. Output: ${loadOutput}`);
    }

    session.domain = domain;
    session.runtimeDir = targetDir;
    session.lastUsed = Date.now();

    if (oldDirectoryMoved) fs.rmSync(backupDir, { recursive: true, force: true });
    console.log(`[DOMAIN][${userId}] Domain '${domain}' loaded successfully.`);
    return { loadOutput, domainData, prologPath };
  } catch (error) {
    console.error(`[DOMAIN][${userId}] Domain switch failed:`, error);

    try {
      if (isSessionAvailable(session)) await executeProlog(session, "unload_all", 5000);

      if (newDirectoryInstalled && fs.existsSync(targetDir)) {
        fs.rmSync(targetDir, { recursive: true, force: true });
      }
      if (oldDirectoryMoved && fs.existsSync(backupDir)) {
        fs.renameSync(backupDir, targetDir);
      }

      if (oldDomain && oldRuntimeDir && fs.existsSync(oldRuntimeDir) && isSessionAvailable(session)) {
        const oldPath = oldRuntimeDir.replace(/\\/g, "/");
        await executeProlog(session, `set_runtime_dir(${toPrologAtom(oldPath)})`, 5000);
        const restoreOutput = await executeProlog(session, "load_all", COMMAND_TIMEOUT);
        if (restoreOutput.includes("PROLOG_COMMAND_ERROR")) {
          throw new Error(`Previous domain reload failed: ${restoreOutput}`);
        }
        session.domain = oldDomain;
        session.runtimeDir = oldRuntimeDir;
      } else {
        session.domain = null;
        session.runtimeDir = null;
      }
    } catch (restoreError) {
      session.domain = null;
      session.runtimeDir = null;
      console.error(`[DOMAIN][${userId}] Previous domain restoration failed:`, restoreError);
    }

    fs.rmSync(stagingDir, { recursive: true, force: true });
    throw error;
  }
}

async function endUserSession(userId) {
  const closing = sessionClosures.get(userId);
  if (closing) return closing;

  const operation = (async () => {
    const session = getSession(userId);
    if (!session) return false;

    clearInteractiveTimeout(session);
    const interactiveRunning = session.activeCommand?.status === "running";

    if (interactiveRunning) {
      session.activeCommand.status = "cancelled";
      session.activeCommand.finishedAt = Date.now();
      session.failed = true;
      session.ready = false;
      if (session.prolog && !session.prolog.killed) session.prolog.kill("SIGKILL");
    } else {
      try {
        await runExclusive(session, async () => {
          if (isSessionAvailable(session)) {
            try {
              await executeProlog(session, "end_session", 3000);
            } catch (error) {
              console.warn(`[SESSION][${userId}] Graceful shutdown failed: ${error.message}`);
            }
          }
        });
      } catch (error) {
        console.warn(`[SESSION][${userId}] Shutdown queue error: ${error.message}`);
      }

      if (session.prolog && !session.prolog.killed && !session.closed) {
        session.prolog.kill();
      }
    }

    if (userSessions.get(userId) === session) userSessions.delete(userId);
    console.log(`[SESSION][${userId}] Ended.`);
    return true;
  })();

  sessionClosures.set(userId, operation);
  try {
    return await operation;
  } finally {
    if (sessionClosures.get(userId) === operation) sessionClosures.delete(userId);
  }
}

let cleanupRunning = false;
async function cleanupOldSessions() {
  if (cleanupRunning) return;
  cleanupRunning = true;

  try {
    const now = Date.now();
    for (const [userId, session] of userSessions.entries()) {
      if (session.activeCommand?.status === "running") continue;
      if (now - session.lastUsed > SESSION_TIMEOUT) {
        console.log(`[CLEANUP] Inactive session: ${userId}`);
        await endUserSession(userId);
      }
    }
  } catch (error) {
    console.error("[CLEANUP] Error:", error);
  } finally {
    cleanupRunning = false;
  }
}

const cleanupTimer = setInterval(cleanupOldSessions, 5 * 60 * 1000);
cleanupTimer.unref();

function requireUserId(value) {
  if (!validateUserId(value)) {
    const error = new Error("Invalid or missing userId.");
    error.status = 400;
    throw error;
  }
}

function apiError(res, error, fallbackStatus = 500) {
  const status = Number.isInteger(error.status) ? error.status : fallbackStatus;
  return res.status(status).json({
    success: false,
    error: error.message || "Request failed."
  });
}

// API: initialize session
app.post("/prolog/init-session", async (req, res) => {
  const { userId } = req.body || {};
  try {
    requireUserId(userId);
    await getOrCreateSession(userId);
    return res.json({ success: true, message: "Session initialized.", userId });
  } catch (error) {
    console.error(`[API][${userId}] Init error:`, error);
    return apiError(res, error);
  }
});

// API: end session
app.post("/prolog/end-session", async (req, res) => {
  const { userId } = req.body || {};
  try {
    requireUserId(userId);
    await endUserSession(userId);
    return res.json({ success: true, message: "Session ended." });
  } catch (error) {
    console.error(`[API][${userId}] End session error:`, error);
    return apiError(res, error);
  }
});

// API: list sessions (administrative endpoint; protect before public deployment)
app.get("/prolog/list-sessions", (req, res) => {
  const sessions = Array.from(userSessions.entries()).map(([userId, session]) => ({
    userId,
    domain: session.domain,
    lastUsed: new Date(session.lastUsed).toISOString(),
    active: isSessionAvailable(session),
    interactive: session.activeCommand?.status === "running"
  }));
  return res.json({ success: true, sessions, count: sessions.length });
});

// API: select domain
app.post("/prolog/select-domain", async (req, res) => {
  const { domain, userId } = req.body || {};
  try {
    if (!validateDomain(domain)) {
      const error = new Error("Invalid or missing domain.");
      error.status = 400;
      throw error;
    }
    requireUserId(userId);
    if (!supabase) throw new Error("Supabase is not configured. Check SUPABASE_URL and service key.");

    const session = await getOrCreateSession(userId);
    const result = await runExclusive(session, async () => {
      if (!isSessionAvailable(session)) throw new Error("Prolog process is not available.");
      if (session.activeCommand?.status === "running") {
        throw new Error("Cannot change domain while an interactive program is running.");
      }
      session.lastUsed = Date.now();
      return switchDomainForSession(session, domain, userId);
    });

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
    console.error(`[API][${userId}] Domain loading error:`, error);
    return res.status(error.status || 500).json({
      success: false,
      error: `Failed to load domain '${domain}'.`,
      details: error.message
    });
  }
});

// API: execute normal command
app.post("/prolog/command", async (req, res) => {
  const { command, userId } = req.body || {};
  try {
    if (!validateCommand(command)) {
      const error = new Error("No valid Prolog command provided.");
      error.status = 400;
      throw error;
    }
    requireUserId(userId);

    const current = getSession(userId);
    if (!current || !current.domain) {
      const error = new Error("No active domain. Please select a domain first.");
      error.status = 400;
      throw error;
    }

    const output = await sendToProlog(userId, command, COMMAND_TIMEOUT);
    return res.json({
      success: true,
      output: processPrologOutput(output),
      domain: current.domain
    });
  } catch (error) {
    console.error(`[API][${userId}] Command error:`, error);
    return apiError(res, error);
  }
});

// API: start interactive command
app.post("/prolog/interactive/start", async (req, res) => {
  const { command, userId } = req.body || {};
  try {
    if (!validateCommand(command)) {
      const error = new Error("No valid Prolog command provided.");
      error.status = 400;
      throw error;
    }
    requireUserId(userId);
    const result = await startInteractiveCommand(userId, command);
    return res.json({ success: true, ...result });
  } catch (error) {
    console.error(`[API][${userId}] Interactive start error:`, error);
    return apiError(res, error);
  }
});

// API: interactive status
app.get("/prolog/interactive/:commandId", (req, res) => {
  const { commandId } = req.params;
  const userId = req.query.userId;
  if (!validateUserId(userId)) {
    return res.status(400).json({ success: false, error: "Invalid or missing userId." });
  }

  const session = getSession(userId);
  if (!session) return res.status(404).json({ success: false, error: "Prolog session not found." });

  const active = session.activeCommand;
  if (!active || active.commandId !== commandId) {
    return res.status(404).json({ success: false, error: "Interactive command not found." });
  }

  session.lastUsed = Date.now();
  return res.json({ success: true, ...getInteractiveStatus(session) });
});

// API: interactive input
app.post("/prolog/interactive/:commandId/input", async (req, res) => {
  const { commandId } = req.params;
  const { userId, input } = req.body || {};
  try {
    requireUserId(userId);
    if (typeof input !== "string" || !input.trim()) {
      const error = new Error("Input is required.");
      error.status = 400;
      throw error;
    }
    const result = await sendInteractiveInput(userId, commandId, input);
    return res.json(result);
  } catch (error) {
    console.error(`[API][${userId}] Interactive input error:`, error);
    return apiError(res, error, 400);
  }
});

// API: cancel interactive command
app.post("/prolog/interactive/:commandId/cancel", async (req, res) => {
  const { commandId } = req.params;
  const { userId } = req.body || {};
  try {
    requireUserId(userId);
    const result = await cancelInteractiveCommand(userId, commandId);
    return res.json(result);
  } catch (error) {
    console.error(`[API][${userId}] Interactive cancel error:`, error);
    return apiError(res, error, 400);
  }
});

// API: user session status
app.get("/prolog/user-status/:userId", (req, res) => {
  const { userId } = req.params;
  if (!validateUserId(userId)) return res.status(400).json({ success: false, error: "Invalid userId." });

  const session = getSession(userId);
  if (!session) return res.json({ active: false, message: "No active session." });

  return res.json({
    active: isSessionAvailable(session),
    userId,
    domain: session.domain,
    lastUsed: new Date(session.lastUsed).toISOString(),
    interactive: getInteractiveStatus(session)
  });
});

// API: system status (do not expose this endpoint publicly without access control)
app.get("/prolog/status", (req, res) => {
  try {
    const runtimeContents = fs.existsSync(RUNTIME_ROOT) ? fs.readdirSync(RUNTIME_ROOT) : [];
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
    console.error("[API] Status error:", error);
    return res.status(500).json({ success: false, error: error.message });
  }
});

// Health and root
app.get("/", (req, res) => res.json({
  service: "Prolog API Server",
  status: "running",
  version: "3.0.0",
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
    "GET /prolog/status",
    "GET /health"
  ]
}));

app.get("/health", (req, res) => res.json({
  success: true,
  status: "healthy",
  timestamp: new Date().toISOString()
}));

app.use((err, req, res, next) => {
  console.error("[ERROR] Unhandled server error:", err);
  if (res.headersSent) return next(err);
  return res.status(500).json({
    success: false,
    error: "Internal server error.",
    message: err.message
  });
});

let shuttingDown = false;
async function shutdown(signal) {
  if (shuttingDown) return;
  shuttingDown = true;
  console.log(`[SERVER] Received ${signal}. Shutting down...`);
  clearInterval(cleanupTimer);

  const ids = Array.from(userSessions.keys());
  await Promise.allSettled(ids.map(id => endUserSession(id)));

  console.log("[SERVER] All Prolog sessions closed.");
  server.close(() => process.exit(0));
  setTimeout(() => process.exit(1), 5000).unref();
}

process.on("SIGTERM", () => shutdown("SIGTERM"));
process.on("SIGINT", () => shutdown("SIGINT"));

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
  console.log("[SERVER] Staged domain loading enabled.");
  console.log("[SERVER] Interactive Prolog input enabled.");
  console.log("----------------------------------------");
});

server.on("error", error => {
  console.error("[SERVER] Listen error:", error);
  process.exit(1);
});

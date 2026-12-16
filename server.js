
const express = require("express");
const cors = require("cors");
const { spawn } = require("child_process");
const fs = require("fs");
const path = require("path");
const crypto = require("crypto");
const { createClient } = require("@supabase/supabase-js");
const WebSocket = require("ws");

// =========================================================
// CONFIGURATION
// =========================================================

const app = express();

const PORT = process.env.PORT || 10001;
const BUCKET = "prolog-files";

const PROLOG_MAIN = path.join(__dirname, "prolog", "main.pl");
const SWIPL_PATH = process.env.SWIPL_PATH || "swipl";

const RUNTIME_ROOT = path.join(__dirname, "runtime");

const SESSION_TIMEOUT = 30 * 60 * 1000; // 30 minutes
const CLEANUP_INTERVAL = 10 * 60 * 1000;
const COMMAND_TIMEOUT = 30 * 1000;

const MAX_COMMAND_SIZE = 100000;
const MAX_OUTPUT_SIZE = 5 * 1024 * 1024;

console.log("========================================");
console.log("PROLOG SUPABASE SERVER STARTING");
console.log("========================================");
console.log("Node version:", process.version);
console.log("PORT:", PORT);
console.log("SWI-Prolog:", SWIPL_PATH);
console.log("Prolog main file:", PROLOG_MAIN);
console.log("Main file exists:", fs.existsSync(PROLOG_MAIN));

// =========================================================
// EXPRESS
// =========================================================

app.disable("x-powered-by");

app.use(cors());

app.use(express.json({
    limit: "5mb"
}));

// =========================================================
// SUPABASE
// =========================================================

const SUPABASE_URL = process.env.SUPABASE_URL;

const SUPABASE_KEY =
    process.env.SUPABASE_SECRET_KEY ||
    process.env.SUPABASE_SERVICE_ROLE_KEY;

let supabase = null;

if (SUPABASE_URL && SUPABASE_KEY) {
    try {
        supabase = createClient(
            SUPABASE_URL,
            SUPABASE_KEY,
            {
                auth: {
                    persistSession: false,
                    autoRefreshToken: false,
                    detectSessionInUrl: false
                },
                realtime: {
                    transport: WebSocket
                }
            }
        );

        console.log("[INIT] Supabase client initialized.");

    } catch (error) {
        console.error("[INIT] Supabase initialization failed:", error.message);
    }

} else {
    console.error("[INIT] Supabase environment variables are missing.");

    console.error(
        "Required: SUPABASE_URL and SUPABASE_SECRET_KEY"
    );
}

// =========================================================
// RUNTIME DIRECTORY
// =========================================================

try {
    fs.mkdirSync(RUNTIME_ROOT, {
        recursive: true
    });

    console.log("[INIT] Runtime directory:", RUNTIME_ROOT);

} catch (error) {
    console.error("[INIT] Cannot create runtime directory:", error);
}

// =========================================================
// SESSION STORAGE
// =========================================================

// One independent SWI-Prolog process per user.

const userSessions = new Map();

// Prevent simultaneous creation of sessions for the same user.
const sessionCreations = new Map();

// =========================================================
// VALIDATION
// =========================================================

function validateUserId(userId) {
    return (
        typeof userId === "string" &&
        userId.trim().length > 0 &&
        userId.length <= 256
    );
}

function validateDomain(domain) {
    return (
        typeof domain === "string" &&
        /^[a-zA-Z0-9_-]+$/.test(domain)
    );
}

function validateFileName(fileName) {
    return (
        typeof fileName === "string" &&
        fileName.length > 0 &&
        path.basename(fileName) === fileName &&
        /^[a-zA-Z0-9_.-]+\.pl$/i.test(fileName)
    );
}

function prologAtom(value) {
    const escaped = String(value)
        .replace(/\\/g, "\\\\")
        .replace(/'/g, "\\'")
        .replace(/\n/g, "\\n")
        .replace(/\r/g, "\\r")
        .replace(/\t/g, "\\t");

    return `'${escaped}'`;
}

function getUserRuntimeDirectory(userId, domain) {
    const userHash = crypto
        .createHash("sha256")
        .update(userId)
        .digest("hex")
        .slice(0, 24);

    return path.join(
        RUNTIME_ROOT,
        userHash,
        domain
    );
}

// =========================================================
// SUPABASE VALIDATION
// =========================================================

function requireSupabase() {
    if (!supabase) {
        throw new Error(
            "Supabase is not configured. Check SUPABASE_URL and SUPABASE_SECRET_KEY."
        );
    }
}

// =========================================================
// PROLOG OUTPUT PROCESSING
// =========================================================

function processPrologOutput(output) {
    if (!output) {
        return "";
    }

    try {
        return output
            .replace(/\\u([0-9a-fA-F]{4})/g, (match, hex) => {
                return String.fromCharCode(parseInt(hex, 16));
            })
            .replace(/\\n/g, "\n")
            .replace(/\\t/g, "\t");

    } catch (error) {
        console.warn("[UTF8] Output processing error:", error.message);

        return output;
    }
}

// =========================================================
// PROLOG PROCESS CREATION
// =========================================================

async function createPrologProcess(userId) {
    console.log(`[PROLOG][${userId}] Creating process...`);

    if (!fs.existsSync(PROLOG_MAIN)) {
        throw new Error(
            `Prolog main file not found: ${PROLOG_MAIN}`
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
            cwd: __dirname,

            env: {
                ...process.env,
                LANG: "C.UTF-8",
                LC_ALL: "C.UTF-8"
            },

            stdio: [
                "pipe",
                "pipe",
                "pipe"
            ]
        }
    );

    const session = {
        userId,
        prolog,

        domain: null,
        runtimeDir: null,

        lastUsed: Date.now(),

        stdoutBuffer: "",
        stderrBuffer: "",

        pendingCommand: null,

        commandQueue: Promise.resolve(),
        domainQueue: Promise.resolve(),

        closed: false,
        closing: false
    };

    // -----------------------------------------------------
    // STDOUT
    // -----------------------------------------------------

    prolog.stdout.on("data", data => {
        const chunk = data.toString("utf8");

        console.log(
            `[PROLOG STDOUT][${userId}] ${chunk.trim()}`
        );

        session.stdoutBuffer += chunk;

        if (
            session.stdoutBuffer.length > MAX_OUTPUT_SIZE &&
            !session.pendingCommand
        ) {
            session.stdoutBuffer =
                session.stdoutBuffer.slice(-100000);
        }

        const pending = session.pendingCommand;

        if (!pending) {
            return;
        }

        if (!pending.markerSeen) {
            const markerIndex = session.stdoutBuffer.indexOf(
                pending.marker
            );

            if (markerIndex !== -1) {
                pending.output = session.stdoutBuffer.slice(
                    0,
                    markerIndex
                );

                session.stdoutBuffer = session.stdoutBuffer.slice(
                    markerIndex + pending.marker.length
                );

                pending.markerSeen = true;

                scheduleCommandCompletion(session, pending);
            }

        } else {
            // Allow the Prolog top-level to finish writing its
            // result and prompt after the marker.
            scheduleCommandCompletion(session, pending);
        }
    });

    // -----------------------------------------------------
    // STDERR
    // -----------------------------------------------------

    prolog.stderr.on("data", data => {
        const chunk = data.toString("utf8");

        console.error(
            `[PROLOG STDERR][${userId}] ${chunk.trim()}`
        );

        session.stderrBuffer += chunk;

        if (session.stderrBuffer.length > MAX_OUTPUT_SIZE) {
            session.stderrBuffer =
                session.stderrBuffer.slice(-100000);
        }
    });

    // -----------------------------------------------------
    // PROCESS ERRORS
    // -----------------------------------------------------

    prolog.on("error", error => {
        console.error(
            `[PROLOG][${userId}] Process error:`,
            error
        );

        session.closed = true;

        rejectPendingCommand(session, error);

        if (userSessions.get(userId) === session) {
            userSessions.delete(userId);
        }
    });

    // -----------------------------------------------------
    // PROCESS EXIT
    // -----------------------------------------------------

    prolog.on("exit", (code, signal) => {
        console.log(
            `[PROLOG][${userId}] Process exited. Code: ${code}, Signal: ${signal}`
        );

        session.closed = true;

        rejectPendingCommand(
            session,
            new Error(`Prolog process exited with code ${code}`)
        );

        if (userSessions.get(userId) === session) {
            userSessions.delete(userId);
        }
    });

    // -----------------------------------------------------
    // WAIT FOR SPAWN
    // -----------------------------------------------------

    await new Promise((resolve, reject) => {
        const onSpawn = () => {
            cleanup();

            resolve();
        };

        const onError = error => {
            cleanup();

            reject(error);
        };

        const cleanup = () => {
            prolog.removeListener("spawn", onSpawn);
            prolog.removeListener("error", onError);
        };

        prolog.once("spawn", onSpawn);
        prolog.once("error", onError);
    });

    console.log(`[PROLOG][${userId}] Process started.`);

    // Initialize the individual user session.
    await executeProlog(
        session,
        `init_session(${prologAtom(userId)})`,
        10000
    );

    console.log(`[PROLOG][${userId}] Session initialized.`);

    return session;
}

// =========================================================
// COMMAND COMPLETION
// =========================================================

function scheduleCommandCompletion(session, pending) {
    if (pending.completionTimer) {
        clearTimeout(pending.completionTimer);
    }

    pending.completionTimer = setTimeout(() => {
        if (session.pendingCommand !== pending) {
            return;
        }

        if (!pending.markerSeen) {
            return;
        }

        session.pendingCommand = null;

        const stderr = session.stderrBuffer;

        session.stdoutBuffer = "";
        session.stderrBuffer = "";

        clearTimeout(pending.timeoutTimer);

        pending.resolve(
            processPrologOutput(
                [pending.output, stderr]
                    .filter(Boolean)
                    .join("\n")
                    .trim()
            )
        );

    }, 60);
}

function rejectPendingCommand(session, error) {
    const pending = session.pendingCommand;

    if (!pending) {
        return;
    }

    session.pendingCommand = null;

    clearTimeout(pending.timeoutTimer);

    if (pending.completionTimer) {
        clearTimeout(pending.completionTimer);
    }

    pending.reject(error);
}

// =========================================================
// EXECUTE PROLOG COMMAND
// =========================================================

function executePrologNow(session, command, timeout = COMMAND_TIMEOUT) {
    if (session.closed || session.prolog.killed) {
        return Promise.reject(
            new Error("Prolog process is not running.")
        );
    }

    if (typeof command !== "string" || !command.trim()) {
        return Promise.reject(
            new Error("Empty Prolog command.")
        );
    }

    if (command.length > MAX_COMMAND_SIZE) {
        return Promise.reject(
            new Error("Prolog command is too long.")
        );
    }

    const cleanCommand = command.trim();

    // Create a unique marker for this command.
    const marker =
        `__PROLOG_END_${crypto.randomUUID().replace(/-/g, "")}__`;

    // Read the user's query only once.
    // This preserves the same variables when collecting solutions.
    const goal = `
        catch(
            (
                read_term_from_atom(
                    ${prologAtom(cleanCommand)},
                    Goal,
                    [variable_names(Names)]
                ),

                findall(
                    Names,
                    call(Goal),
                    Solutions
                ),

                (
                    Solutions == []
                    ->
                    writeln('false.')

                    ;

                    (
                        Names == []
                        ->
                        writeln('true.')

                        ;

                        (
                            write('Solutions: '),
                            write_term(
                                Solutions,
                                [quoted(true), numbervars(true)]
                            ),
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

        format('~n${marker}~n'),
        flush_output
    `;

    return new Promise((resolve, reject) => {
        session.stdoutBuffer = "";
        session.stderrBuffer = "";

        const pending = {
            marker,
            markerSeen: false,
            output: "",

            resolve,
            reject,

            timeoutTimer: null,
            completionTimer: null
        };

        session.pendingCommand = pending;

        pending.timeoutTimer = setTimeout(() => {
            if (session.pendingCommand !== pending) {
                return;
            }

            session.pendingCommand = null;

            console.error(
                `[PROLOG][${session.userId}] Command timeout: ${cleanCommand}`
            );

            reject(
                new Error(`Prolog command timeout after ${timeout}ms`)
            );

            // A timed-out process may still be executing the
            // previous query. Kill it to avoid mixing responses.
            session.closed = true;

            try {
                session.prolog.kill("SIGKILL");
            } catch (error) {
                console.error("[PROLOG] Kill error:", error.message);
            }

        }, timeout);

        try {
            session.prolog.stdin.write(
                `${goal}.\n`,
                "utf8",
                error => {
                    if (error && session.pendingCommand === pending) {
                        session.pendingCommand = null;

                        clearTimeout(pending.timeoutTimer);

                        reject(error);
                    }
                }
            );

        } catch (error) {
            session.pendingCommand = null;

            clearTimeout(pending.timeoutTimer);

            reject(error);
        }
    });
}

// =========================================================
// SERIALIZED COMMAND EXECUTION
// =========================================================

function executeProlog(session, command, timeout = COMMAND_TIMEOUT) {
    const task = session.commandQueue.then(() => {
        session.lastUsed = Date.now();

        return executePrologNow(
            session,
            command,
            timeout
        );
    });

    session.commandQueue = task.catch(() => {});

    return task;
}

// =========================================================
// GET OR CREATE USER SESSION
// =========================================================

async function getOrCreateSession(userId) {
    if (!validateUserId(userId)) {
        throw new Error("Invalid userId.");
    }

    const existing = userSessions.get(userId);

    if (
        existing &&
        !existing.closed &&
        !existing.prolog.killed
    ) {
        existing.lastUsed = Date.now();

        return existing;
    }

    if (sessionCreations.has(userId)) {
        return await sessionCreations.get(userId);
    }

    const creation = (async () => {
        const session = await createPrologProcess(userId);

        userSessions.set(userId, session);

        return session;
    })();

    sessionCreations.set(userId, creation);

    try {
        return await creation;

    } finally {
        sessionCreations.delete(userId);
    }
}

// =========================================================
// SUPABASE: LIST DOMAIN FILES
// =========================================================

async function listPrologFiles(domain) {
    requireSupabase();

    if (!validateDomain(domain)) {
        throw new Error("Invalid domain name.");
    }

    const allFiles = [];

    let offset = 0;
    const limit = 1000;

    while (true) {
        const { data, error } = await supabase
            .storage
            .from(BUCKET)
            .list(domain, {
                limit,
                offset,
                sortBy: {
                    column: "name",
                    order: "asc"
                }
            });

        if (error) {
            throw new Error(
                `Supabase listing error: ${error.message}`
            );
        }

        const files = data || [];

        allFiles.push(...files);

        if (files.length < limit) {
            break;
        }

        offset += limit;
    }

    return allFiles.filter(file => {
        return (
            file &&
            typeof file.name === "string" &&
            validateFileName(file.name)
        );
    });
}

// =========================================================
// SUPABASE: DOWNLOAD DOMAIN
// =========================================================

async function loadDomain(domain, userId) {
    console.log(
        `[DOMAIN][${userId}] Loading domain: ${domain}`
    );

    requireSupabase();

    if (!validateDomain(domain)) {
        throw new Error("Invalid domain name.");
    }

    const domainDir = getUserRuntimeDirectory(
        userId,
        domain
    );

    console.log(
        `[DOMAIN][${userId}] Runtime directory: ${domainDir}`
    );

    // Every user receives an independent copy of the
    // same shared domain files.
    //
    // Remove old files before downloading the latest version.

    fs.rmSync(domainDir, {
        recursive: true,
        force: true
    });

    fs.mkdirSync(domainDir, {
        recursive: true
    });

    // Files are stored directly in:
    // prolog-files/{domain}/
    //
    // No common/ or students/{userId}/ subdirectories.

    const files = await listPrologFiles(domain);

    console.log(
        `[SUPABASE][${userId}] Found ${files.length} Prolog files in ${domain}.`
    );

    const downloadedFiles = [];
    const failedFiles = [];

    for (const file of files) {
        const fileName = file.name;

        if (!validateFileName(fileName)) {
            continue;
        }

        const storagePath = `${domain}/${fileName}`;

        const localPath = path.resolve(
            domainDir,
            fileName
        );

        if (!localPath.startsWith(path.resolve(domainDir) + path.sep)) {
            throw new Error("Invalid local file path.");
        }

        console.log(
            `[DOWNLOAD][${userId}] ${storagePath}`
        );

        try {
            const { data, error } = await supabase
                .storage
                .from(BUCKET)
                .download(storagePath);

            if (error) {
                throw new Error(error.message);
            }

            if (!data) {
                throw new Error("No file data received.");
            }

            const buffer = Buffer.from(
                await data.arrayBuffer()
            );

            fs.writeFileSync(localPath, buffer);

            downloadedFiles.push(fileName);

            console.log(
                `[DOWNLOAD][${userId}] Saved ${fileName}: ${buffer.length} bytes`
            );

        } catch (error) {
            failedFiles.push({
                file: fileName,
                error: error.message
            });

            console.error(
                `[DOWNLOAD][${userId}] Failed ${fileName}:`,
                error.message
            );
        }
    }

    if (files.length > 0 && downloadedFiles.length === 0) {
        throw new Error(
            "No Prolog files could be downloaded from Supabase."
        );
    }

    console.log(
        `[DOMAIN][${userId}] Downloaded ${downloadedFiles.length}/${files.length} files.`
    );

    if (failedFiles.length > 0) {
        console.warn(
            `[DOMAIN][${userId}] Failed files:`,
            failedFiles
        );
    }

    return {
        directory: domainDir,
        files: downloadedFiles,
        failedFiles
    };
}

// =========================================================
// SELECT DOMAIN - SERIALIZED PER USER
// =========================================================

async function selectDomainForSession(session, domain) {
    const task = session.domainQueue.then(async () => {
        const userId = session.userId;

        // 1. Download shared domain files into this user's directory.
        const result = await loadDomain(domain, userId);

        const prologPath = result.directory.replace(/\\/g, "/");

        // 2. Unload the previous domain.
        await executeProlog(
            session,
            "unload_all",
            10000
        );

        // 3. Configure the new runtime directory.
        await executeProlog(
            session,
            `set_runtime_dir(${prologAtom(prologPath)})`,
            10000
        );

        // 4. Load every .pl file in the domain directory.
        const loadResult = await executeProlog(
            session,
            "load_all",
            COMMAND_TIMEOUT
        );

        session.domain = domain;
        session.runtimeDir = prologPath;
        session.lastUsed = Date.now();

        console.log(
            `[DOMAIN][${userId}] Domain ${domain} successfully loaded.`
        );

        return {
            success: true,
            domain,
            directory: prologPath,
            files: result.files,
            failedFiles: result.failedFiles,
            output: loadResult
        };
    });

    session.domainQueue = task.catch(() => {});

    return task;
}

// =========================================================
// END SESSION
// =========================================================

async function closeSession(userId) {
    const session = userSessions.get(userId);

    if (!session) {
        return false;
    }

    session.closing = true;

    console.log(
        `[SESSION][${userId}] Closing session...`
    );

    try {
        if (!session.closed && !session.prolog.killed) {
            await executeProlog(
                session,
                "end_session",
                5000
            );
        }

    } catch (error) {
        console.warn(
            `[SESSION][${userId}] Graceful shutdown failed:`,
            error.message
        );

    } finally {
        session.closed = true;

        if (!session.prolog.killed) {
            session.prolog.kill("SIGTERM");
        }

        if (userSessions.get(userId) === session) {
            userSessions.delete(userId);
        }
    }

    return true;
}

// =========================================================
// CLEANUP INACTIVE SESSIONS
// =========================================================

async function cleanupOldSessions() {
    const now = Date.now();

    for (const [userId, session] of userSessions.entries()) {
        if (
            !session.closing &&
            now - session.lastUsed > SESSION_TIMEOUT
        ) {
            console.log(
                `[CLEANUP] Removing inactive session: ${userId}`
            );

            await closeSession(userId);
        }
    }
}

const cleanupTimer = setInterval(
    cleanupOldSessions,
    CLEANUP_INTERVAL
);

cleanupTimer.unref();

// =========================================================
// API: INITIALIZE SESSION
// =========================================================

app.post("/prolog/init-session", async (req, res) => {
    const { userId } = req.body;

    if (!validateUserId(userId)) {
        return res.status(400).json({
            success: false,
            error: "Invalid or missing userId."
        });
    }

    try {
        const session = await getOrCreateSession(userId);

        session.lastUsed = Date.now();

        return res.json({
            success: true,
            message: "Session initialized.",
            userId
        });

    } catch (error) {
        console.error(
            `[API][${userId}] Session initialization error:`,
            error
        );

        return res.status(500).json({
            success: false,
            error: error.message
        });
    }
});

// =========================================================
// API: END SESSION
// =========================================================

app.post("/prolog/end-session", async (req, res) => {
    const { userId } = req.body;

    if (!validateUserId(userId)) {
        return res.status(400).json({
            success: false,
            error: "Invalid or missing userId."
        });
    }

    try {
        const ended = await closeSession(userId);

        return res.json({
            success: true,
            message: ended
                ? "Session ended."
                : "No active session.",
            userId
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

// =========================================================
// API: LIST ACTIVE SESSIONS
// =========================================================

app.get("/prolog/list-sessions", (req, res) => {
    const sessions = Array.from(
        userSessions.entries()
    ).map(([userId, session]) => ({
        userId,
        domain: session.domain,
        lastUsed: new Date(session.lastUsed).toISOString(),
        active:
            !session.closed &&
            !session.prolog.killed
    }));

    return res.json({
        success: true,
        sessions,
        count: sessions.length
    });
});

// =========================================================
// API: SELECT DOMAIN
// =========================================================

app.post("/prolog/select-domain", async (req, res) => {
    const { domain, userId } = req.body;

    console.log(
        `[API][${userId}] Select domain: ${domain}`
    );

    if (!validateUserId(userId)) {
        return res.status(400).json({
            success: false,
            error: "Invalid or missing userId."
        });
    }

    if (!validateDomain(domain)) {
        return res.status(400).json({
            success: false,
            error: "Invalid or missing domain."
        });
    }

    try {
        const session = await getOrCreateSession(userId);

        const result = await selectDomainForSession(
            session,
            domain
        );

        return res.json({
            success: true,
            message: `Domain '${domain}' loaded successfully.`,
            domain: result.domain,
            directory: result.directory,
            files: result.files,
            failedFiles: result.failedFiles,
            output: result.output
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

// =========================================================
// API: EXECUTE PROLOG COMMAND
// =========================================================

app.post("/prolog/command", async (req, res) => {
    const { command, userId } = req.body;

    if (!validateUserId(userId)) {
        return res.status(400).json({
            success: false,
            error: "Invalid or missing userId."
        });
    }

    if (
        typeof command !== "string" ||
        !command.trim()
    ) {
        return res.status(400).json({
            success: false,
            error: "No command provided."
        });
    }

    if (command.length > MAX_COMMAND_SIZE) {
        return res.status(400).json({
            success: false,
            error: "Command is too long."
        });
    }

    const session = userSessions.get(userId);

    if (
        !session ||
        session.closed ||
        session.prolog.killed
    ) {
        return res.status(400).json({
            success: false,
            error: "No active session. Please initialize a session first."
        });
    }

    if (!session.domain) {
        return res.status(400).json({
            success: false,
            error: "No domain selected. Please select a domain first."
        });
    }

    try {
        console.log(
            `[API][${userId}] Executing: ${command.trim()}`
        );

        const output = await executeProlog(
            session,
            command,
            COMMAND_TIMEOUT
        );

        return res.json({
            success: true,
            output
        });

    } catch (error) {
        console.error(
            `[API][${userId}] Command execution error:`,
            error
        );

        return res.status(500).json({
            success: false,
            error: error.message || "Prolog execution failed."
        });
    }
});

// =========================================================
// API: USER SESSION STATUS
// =========================================================

app.get("/prolog/user-status/:userId", (req, res) => {
    const { userId } = req.params;

    const session = userSessions.get(userId);

    if (
        !session ||
        session.closed ||
        session.prolog.killed
    ) {
        return res.json({
            active: false,
            message: "No active session."
        });
    }

    return res.json({
        active: true,
        userId,
        domain: session.domain,
        lastUsed: new Date(session.lastUsed).toISOString()
    });
});

// =========================================================
// API: SYSTEM STATUS
// =========================================================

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
                nodeVersion: process.version,
                encoding: "utf8"
            },

            prolog: {
                executable: SWIPL_PATH,
                mainFile: PROLOG_MAIN,
                mainFileExists: fs.existsSync(PROLOG_MAIN)
            },

            supabase: {
                configured: Boolean(supabase),
                bucket: BUCKET
            },

            runtime: {
                exists: fs.existsSync(RUNTIME_ROOT),
                path: RUNTIME_ROOT,
                contents: runtimeContents
            }
        });

    } catch (error) {
        console.error("[API] Status error:", error);

        return res.status(500).json({
            success: false,
            error: error.message
        });
    }
});

// =========================================================
// HEALTH CHECK
// =========================================================

app.get("/health", (req, res) => {
    return res.status(200).json({
        success: true,
        status: "running",
        service: "Prolog API Server",
        supabaseConfigured: Boolean(supabase),
        prologMainExists: fs.existsSync(PROLOG_MAIN),
        activeSessions: userSessions.size
    });
});

// =========================================================
// ROOT
// =========================================================

app.get("/", (req, res) => {
    return res.json({
        service: "Prolog API Server",
        status: "running",
        version: "2.0.0",
        encoding: "UTF-8",
        activeSessions: userSessions.size,

        endpoints: [
            "GET /health",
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

// =========================================================
// ERROR HANDLING
// =========================================================

app.use((err, req, res, next) => {
    console.error("[ERROR] Unhandled Express error:", err);

    if (res.headersSent) {
        return next(err);
    }

    return res.status(500).json({
        success: false,
        error: "Internal server error.",
        details: err.message
    });
});

// =========================================================
// START SERVER
// =========================================================

const server = app.listen(PORT, "0.0.0.0", () => {
    console.log("========================================");
    console.log("PROLOG API SERVER RUNNING");
    console.log("========================================");
    console.log("Port:", PORT);
    console.log("Runtime:", RUNTIME_ROOT);
    console.log("Prolog:", SWIPL_PATH);
    console.log("Supabase configured:", Boolean(supabase));
    console.log("Main Prolog file exists:", fs.existsSync(PROLOG_MAIN));
    console.log("Multi-user sessions: ENABLED");
    console.log("========================================");
});

// =========================================================
// GRACEFUL SHUTDOWN
// =========================================================

let shuttingDown = false;

async function shutdown(signal) {
    if (shuttingDown) {
        return;
    }

    shuttingDown = true;

    console.log(`[SERVER] Received ${signal}. Shutting down...`);

    clearInterval(cleanupTimer);

    const userIds = Array.from(userSessions.keys());

    await Promise.allSettled(
        userIds.map(userId => closeSession(userId))
    );

    server.close(() => {
        console.log("[SERVER] HTTP server closed.");
        process.exit(0);
    });

    // Safety timeout if connections do not close.
    setTimeout(() => {
        console.error("[SERVER] Forced shutdown.");
        process.exit(1);
    }, 10000).unref();
}

process.on("SIGTERM", () => {
    shutdown("SIGTERM");
});

process.on("SIGINT", () => {
    shutdown("SIGINT");
});

process.on("unhandledRejection", reason => {
    console.error("[SERVER] Unhandled promise rejection:", reason);
});

console.log("[INIT] Server initialization completed.");

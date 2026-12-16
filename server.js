
async function loadDomain(domain, userId) {
  if (!validateDomain(domain)) {
    throw new Error("Invalid domain name.");
  }

  if (!validateUserId(userId)) {
    throw new Error("Invalid user ID.");
  }

  const domainDir = getUserRuntimeDir(userId, domain);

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
    const localPath = path.join(domainDir, file.name);

    await downloadPrologFile(storagePath, localPath);
  }

  const downloadedFiles = fs
    .readdirSync(domainDir)
    .filter(file => file.toLowerCase().endsWith(".pl"));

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

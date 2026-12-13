/*
 * Copyright 2015-2026 Jason Winning
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 *
 */

package org.hypernomicon.util.file;

import org.hypernomicon.fileManager.FileManager;
import org.hypernomicon.fts.IndexEvent;
import org.hypernomicon.model.Exceptions.HyperDataException;
import org.hypernomicon.util.file.deletion.FileDeletion;

import static org.hypernomicon.App.*;
import static org.hypernomicon.Const.*;
import static org.hypernomicon.model.HyperDB.*;
import static org.hypernomicon.util.DesktopUtil.*;
import static org.hypernomicon.util.StringUtil.*;
import static org.hypernomicon.util.UIUtil.*;
import static org.hypernomicon.util.Util.*;
import static org.hypernomicon.util.file.deletion.FileDeletion.DeletionResult.*;

import java.io.*;
import java.net.MalformedURLException;
import java.net.URI;
import java.nio.channels.*;
import java.nio.charset.Charset;
import java.nio.file.*;
import java.nio.file.attribute.BasicFileAttributes;
import java.nio.file.attribute.DosFileAttributeView;
import java.security.*;
import java.time.Instant;
import java.util.*;
import java.util.function.Consumer;
import java.util.regex.Pattern;

import org.apache.commons.io.*;
import org.apache.commons.io.function.IOConsumer;
import org.apache.commons.lang3.mutable.MutableBoolean;

//---------------------------------------------------------------------------

public class FilePath implements Comparable<FilePath>
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private final InnerFilePath innerVal;

  private static volatile Consumer<IndexEvent> indexEventHook;

//---------------------------------------------------------------------------

  FilePath(File file)      { innerVal = new InnerFilePath(file); }
  FilePath(Path path)      { innerVal = new InnerFilePath(path); }
  FilePath(String pathStr) { innerVal = new InnerFilePath(pathStr); }

  FilePath(Path path, Path realPath) { innerVal = new InnerFilePath(path, realPath); }

//---------------------------------------------------------------------------

  /**
   * Return the canonical {@link FilePath} for the given path. When the {@link FilePathRegistry}
   * is active and the path is absolute, the registry is consulted to ensure a single instance
   * per real filesystem path. Otherwise a fresh instance is returned.
   */
  public static FilePath of(Path path)
  {
    if (path == null) return null;

    FilePathRegistry registry = FilePathRegistry.instance();

    if (registry.isActive() && path.isAbsolute())
      return registry.getOrCreate(path);

    return new FilePath(path);
  }

  /** @see #of(Path) */
  public static FilePath of(File file)
  {
    return (file == null) ? null : of(file.toPath());
  }

  /** @see #of(Path) */
  public static FilePath of(String str)
  {
    if (str == null) return null;
    if (str.isBlank()) return new FilePath(str);

    return of(Paths.get(str));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public File toFile()                  { return innerVal.getFile(); }
  public Path toPath()                  { return innerVal.getPath(); }
  public URI toURI()                    { return nullSwitch(toFile(), null, File::toURI); }
  public boolean exists()               { return toFile().exists(); }
  public long size() throws IOException { return Files.size(toPath()); }
  public boolean isFile()               { return toFile().isFile();  }
  public boolean isDirectory()          { return toFile().isDirectory(); }
  public FilePath getParent()           { return nullSwitch(nullSwitch(toPath(), null, Path::getParent), null, FilePath::of); }

  /**
   * Returns the file's last-modified time. Unlike the legacy {@code File.lastModified()},
   * this surfaces failure instead of silently returning the epoch, so a missing or
   * unreadable file cannot be mistaken for one genuinely modified in 1970.
   *
   * @throws IOException if the file does not exist or its modification time cannot be read
   */
  public Instant lastModified() throws IOException
  {
    // Truncate to milliseconds deliberately: no caller needs finer granularity, and a
    // coarse, stable value avoids sub-millisecond equality mismatches in change detection.

    return Instant.ofEpochMilli(Files.getLastModifiedTime(toPath()).toMillis());
  }


  /** Set the hook that receives index events for file move/copy/write operations.
   *  Wired by AbstractHyperDB to {@code indexer::queueEvent} during FTS startup. */
  public static void setIndexEventHook(Consumer<IndexEvent> hook) { indexEventHook = hook; }

  /**
   * @see File#deleteOnExit()
   */
  public void deleteOnExit()            { toFile().deleteOnExit(); }

  /**
   * Gets the extension of a filename.
   * <p>
   * This method returns the textual part of the filename after the last dot.
   * There must be no directory separator after the dot.
   * <pre>
   * foo.txt      --&gt; "txt"
   * a/b/c.jpg    --&gt; "jpg"
   * a/b.txt/c    --&gt; ""
   * a/b/c        --&gt; ""
   * </pre>
   * <p>
   * The output will be the same irrespective of the machine that the code is running on.
   *
   * @return the extension of the file or an empty string if none exists or {@code null}
   * if the filename is {@code null}.
   */
  public String getExtensionOnly()      { return FilenameUtils.getExtension(toString()); }

  /**
   * Copy this file to the destination. Delegates to {@link #filesCopy}, which handles
   * watcher stop/restart, and FTS index notification (queues a CREATE event for the
   * destination if it is under the database root). If the destination exists and
   * {@code confirmOverwrite} is true, prompts the user.
   * @return true if the copy succeeded, false if the user cancelled
   */
  public boolean copyTo(FilePath destFilePath, boolean confirmOverwrite) throws IOException { return moveOrCopy(destFilePath, confirmOverwrite, false); }

  /**
   * Move this file to the destination. Delegates to {@link #filesMove}, which handles
   * watcher stop/restart, registry eviction of the source path, and FTS index notification
   * (queues a MOVE, CREATE, or DELETE event depending on whether the source and destination
   * are under the database root). If the destination exists and {@code confirmOverwrite}
   * is true, prompts the user.
   * @return true if the move succeeded, false if the user cancelled
   */
  public boolean moveTo(FilePath destFilePath, boolean confirmOverwrite) throws IOException { return moveOrCopy(destFilePath, confirmOverwrite, true); }

  /**
   * Rename this file within the same directory. Delegates to {@link #moveTo}, which
   * handles watcher stop/restart, registry eviction, and FTS index notification.
   * Never replaces anything: throws {@link FileAlreadyExistsException} if another file
   * or folder already has the new name (see {@link #checkNewNameNotTaken}).
   * @return true if the rename succeeded
   */
  public boolean renameTo(String newNameStr) throws IOException { checkNewNameNotTaken(newNameStr); return moveOrCopy(getDirOnly().resolve(newNameStr), false, true); }

  public static boolean isEmpty(FilePath filePath) { return (filePath == null) || strNullOrBlank(filePath.toString()); }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Return a {@link FilePath} for the canonical real path, resolving any symlinks/aliases.
   * Returns this instance unchanged if the real path cannot be resolved (e.g. file does not exist).
   */
  public FilePath toRealFilePath()
  {
    Path real = innerVal.getRealPath();

    if (real != null)
      return FilePath.of(real);

    System.out.println("FilePath.toRealFilePath: could not resolve real path for " + this);
    return this;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Compares two filename strings using filesystem-aware rules: case normalization
   * via {@link FilenameRules}, and natural numeric ordering for trailing numbers
   * (so "Chapter 2.pdf" sorts before "Chapter 10.pdf").
   */
  public static int compareFileNames(String name1, String name2)
  {
    if (strNullOrBlank(name1)) return strNullOrBlank(name2) ? 0 : -1;
    if (strNullOrBlank(name2)) return 1;

    FilenameRules rules = FilenameRules.current();

    if (Character.isDigit(name1.charAt(name1.length() - 1)) &&
        Character.isDigit(name2.charAt(name2.length() - 1)))
    {
      PrefixAndNumber pn1 = splitIntoPrefixAndNumber(name1),
                      pn2 = splitIntoPrefixAndNumber(name2);

      if ((pn1.number() >= 0) && (pn2.number() >= 0) && rules.normalize(pn1.prefix()).equals(rules.normalize(pn2.prefix())))
        return pn1.number() - pn2.number();
    }

    return rules.normalize(name1).compareTo(rules.normalize(name2));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Compares two relative path strings using filesystem-aware normalization on
   * each path component.
   */
  public static int comparePaths(String path1, String path2)
  {
    if (strNullOrBlank(path1)) return strNullOrBlank(path2) ? 0 : -1;
    if (strNullOrBlank(path2)) return 1;

    String[] parts1 = path1.split("[/\\\\]"),
             parts2 = path2.split("[/\\\\]");

    int len = Math.min(parts1.length, parts2.length);

    for (int ndx = 0; ndx < len; ndx++)
    {
      int cmp = compareFileNames(parts1[ndx], parts2[ndx]);
      if (cmp != 0) return cmp;
    }

    return parts1.length - parts2.length;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override public int hashCode()               { return innerVal.hashCode(); }
  @Override public String toString()            { return innerVal.getPathStr(); }
  @Override public int compareTo(FilePath o)    { return toPath().compareTo(o.toPath()); }
  @Override public boolean equals(Object other) { return (other instanceof FilePath oFilePath) && innerVal.equals(oFilePath.innerVal); }

  /**
   * If this file is a directory, will return just the directory name. If it is not a directory, will return just the file name.
   */
  public FilePath getNameOnly() { return new FilePath(FilenameUtils.getName(toString())); }

  /**
   * If this file is a directory, will return the entire path. If it is not a directory, will return the parent directory.
   */
  public FilePath getDirOnly() { return isDirectory() ? this : FilePath.of(FilenameUtils.getFullPathNoEndSeparator(toString())); }

  /**
   * this = base, parameter = relative, output = resolved
   */
  public FilePath resolve(FilePath relativeFilePath) { return FilePath.of(toPath().resolve(relativeFilePath.toPath())); }

  /**
   * this = base, parameter = relative, output = resolved
   */
  public FilePath resolve(String relativeStr) { return FilePath.of(toPath().resolve(Paths.get(relativeStr.strip()))); }

  /**
   * this = base, parameters = relative parts, output = resolved
   */
  public FilePath resolve(String... relativeStrs)
  {
    Path path = toPath();

    for (String part : relativeStrs)
      path = path.resolve(Paths.get(part.strip()));

    return FilePath.of(path);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * this = base, parameter = resolved, output = relative
   */
  public FilePath relativize(FilePath resolvedFilePath)
  {
    try { return new FilePath(toPath().relativize(resolvedFilePath.toPath())); }
    catch (IllegalArgumentException e) { return null; }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Central function for moving files and directories. All database-relevant {@code Files.move}
   * calls should go through this method. Handles watcher stop/restart (if paths are under the
   * DB root), registry eviction (for files only; directory moves rely on the caller's
   * {@code path.assign()} -> {@code onSubtreeMoved()} for registry re-keying), and index
   * event notification via the hook set by {@link #setIndexEventHook}.
   * <p>
   * This is the low-level primitive. It is intentionally public so that callers that manage
   * their own validation, overwrite policy, and record re-keying (e.g. directory operations
   * like {@link #renameDirectory} and {@code HDT_Folder.moveToNewParent}) can invoke it
   * directly, bypassing {@link #moveTo}. Do not route those through {@code moveTo}: that goes
   * through {@code moveOrCopy}, whose overwrite handling ({@code FileDeletion.ofFile}) and
   * import notification ({@code isFile}) are file-oriented and wrong for directory moves.
   */
  public static void filesMove(FilePath src, FilePath dest) throws IOException
  {
    boolean srcUnderRoot  = src .isUnderDbRoot(),
            destUnderRoot = dest.isUnderDbRoot(),
            startWatcher = (srcUnderRoot || destUnderRoot) && folderTreeWatcher.stop();

    try
    {
      boolean srcIsDir = src.isDirectory();

      Files.move(src.toPath(), dest.toPath(), StandardCopyOption.REPLACE_EXISTING);

      if (srcIsDir == false)
        FilePathRegistry.instance().evict(src);

      Consumer<IndexEvent> hookSnapshot = indexEventHook;

      if (hookSnapshot != null)
      {
        if (srcUnderRoot && destUnderRoot)
          hookSnapshot.accept(IndexEvent.move(src, dest, srcIsDir));
        else if (destUnderRoot)
          hookSnapshot.accept(IndexEvent.create(dest, srcIsDir));
        else if (srcUnderRoot)
          hookSnapshot.accept(IndexEvent.delete(src, srcIsDir));
      }
    }
    finally
    {
      if (startWatcher)
        folderTreeWatcher.createNewWatcherAndStart();
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Central function for copying files. All database-relevant {@code Files.copy} calls should
   * go through this method. Handles watcher stop/restart (if paths are under the DB root) and
   * index event notification via the hook set by {@link #setIndexEventHook}.
   * <p>
   * This is the low-level primitive, intentionally public so that callers managing their own
   * validation and overwrite policy can invoke it directly, bypassing the file-oriented
   * {@link #copyTo} / {@code moveOrCopy} layer.
   */
  public static void filesCopy(FilePath src, FilePath dest) throws IOException
  {
    boolean srcUnderRoot  = src .isUnderDbRoot(),
            destUnderRoot = dest.isUnderDbRoot(),
            startWatcher = (srcUnderRoot || destUnderRoot) && folderTreeWatcher.stop();

    try
    {
      Files.copy(src.toPath(), dest.toPath(), StandardCopyOption.REPLACE_EXISTING);

      Consumer<IndexEvent> hookSnapshot = indexEventHook;

      if ((hookSnapshot != null) && destUnderRoot)
        hookSnapshot.accept(IndexEvent.create(dest, false));
    }
    finally
    {
      if (startWatcher)
        folderTreeWatcher.createNewWatcherAndStart();
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Central function for writing a file whose contents the program produces itself, such as a
   * document a library saves, rather than copying or moving an existing file. All database-relevant
   * writes of that kind should go through this method. Handles watcher stop/restart (if the path is
   * under the DB root) and index event notification via the hook set by {@link #setIndexEventHook},
   * and owes the File Manager a refresh, as {@link #copyTo} does. The writer is given a buffered
   * stream, which this method closes.
   */
  public static void filesWrite(FilePath dest, IOConsumer<OutputStream> writer) throws IOException
  {
    boolean destUnderRoot = dest.isUnderDbRoot(),
            startWatcher = destUnderRoot && folderTreeWatcher.stop();

    try
    {
      try (OutputStream os = new BufferedOutputStream(Files.newOutputStream(dest.toPath())))
      {
        writer.accept(os);
      }

      Consumer<IndexEvent> hookSnapshot = indexEventHook;

      if ((hookSnapshot != null) && destUnderRoot)
        hookSnapshot.accept(IndexEvent.create(dest, false));
    }
    finally
    {
      if (startWatcher)
        folderTreeWatcher.createNewWatcherAndStart();
    }

    FileManager.setNeedRefresh();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** Returns true if this path is under the currently loaded database's root folder. */
  public boolean isUnderDbRoot()
  {
    FilePath rootPath = ((db == null) || db.isOffline()) ? null : db.getRootPath();
    return (isEmpty(rootPath) == false) && rootPath.contains(this);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Returns a String of the path relative to the database root, with forward slashes
   * whatever the platform, when the path is under that root; otherwise the full path in
   * native form, so that it can be copied and pasted (a dialog preview, for one, can show
   * a file being imported from outside the database). A database travels between
   * platforms, so a path under its root reads the same wherever it is shown.
   */
  public String toDbRelativeStr()
  {
    return isUnderDbRoot() ? db.getRootPath().relativize(this).toString().replace('\\', '/') : toString();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Throws if another file or folder in this file's directory already has the name
   * {@code newNameStr}, since a rename never replaces anything. A name that differs only
   * in case (on a case-insensitive file system) belongs to this same file, so it is not
   * taken.
   *
   * @param newNameStr the new filename (leaf name only)
   * @throws FileAlreadyExistsException if another file or folder already has that name
   */
  public void checkNewNameNotTaken(String newNameStr) throws FileAlreadyExistsException
  {
    FilePath destFilePath = getDirOnly().resolve(newNameStr);

    if (destFilePath.exists() && (equals(destFilePath) == false))
      throw new FileAlreadyExistsException(destFilePath.toString(), null, "A " + (destFilePath.isDirectory() ? "folder" : "file") + " with that name already exists");
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private boolean moveOrCopy(FilePath destFilePath, boolean confirmOverwrite, boolean move) throws IOException
  {
    if (equals(destFilePath))
      throw new IOException("Source file is the same as the destination file.");

    if (destFilePath.exists() && confirmOverwrite)
    {
      if (ui == null)
        return false;

      if (confirmDialog("Destination file exists. Overwrite?", false) == false)
        return false;

      if (FileDeletion.ofFile(destFilePath).interactive().execute() != SUCCESS)
        return false;
    }

    if (move)
    {
      boolean fromUnentered = (ui != null) && (db != null) && db.isOnline() && isFile() && getParent().equals(db.unenteredPath());

      filesMove(this, destFilePath);

      if (fromUnentered)
        ui.notifyOfImport(this);
    }
    else
      filesCopy(this, destFilePath);

    FileManager.setNeedRefresh();

    return true;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static final Pattern invalidCharsPattern = Pattern.compile("[\\\\/:*?\"<>|']");

  public static String removeInvalidFileNameChars(CharSequence fileTitle)
  {
    return convertToEnglishChars(fileTitle).replaceAll(invalidCharsPattern.pattern(), "");
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Returns true if {@code filename} fails the minimal validation that any sensible
   * filename-component operation should apply: the string equals {@code "."} or {@code ".."},
   * or contains NUL ({@code 0x00}) or forward slash. These violations make the string
   * structurally meaningless as a filename component on any operating system, independent
   * of cross-platform portability concerns.
   * <p>
   * Empty string is intentionally NOT a failure here; {@code normalize} uses empty to
   * represent the root component, while {@code isFilenameValid} rejects it separately as
   * a blank-input case.
   */
  static boolean failsMinimalFilenameValidation(String filename)
  {
    if (".".equals(filename) || "..".equals(filename)) return true;

    for (int ndx = 0; ndx < filename.length(); ndx++)
    {
      char ch = filename.charAt(ndx);

      if ((ch == '\0') || (ch == '/')) return true;
    }

    return false;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** Windows reserved device names. Case-insensitive; apply to the part before the first dot. */
  private static final Set<String> WINDOWS_RESERVED_DEVICE_NAMES = Set.of
  (
    "CON" , "PRN" , "AUX" , "NUL" ,
    "COM0", "COM1", "COM2", "COM3", "COM4", "COM5", "COM6", "COM7", "COM8", "COM9",
    "LPT0", "LPT1", "LPT2", "LPT3", "LPT4", "LPT5", "LPT6", "LPT7", "LPT8", "LPT9"
  );

  /**
   * Validates a single-component filename for cross-platform portability. Performs no I/O.
   * <p>
   * Hypernomicon databases are commonly kept on cloud-sync services (Dropbox, OneDrive,
   * Nextcloud) and synced across Windows, macOS, and Linux. A filename that is valid on
   * the current OS but rejected by Windows will break the sync: the cloud service either
   * refuses the file, silently renames it, or flags a conflict, leaving the database XML
   * referring to a name that doesn't exist on disk on the other machine. To avoid that,
   * the check applies the union of every supported platform's restrictions even when
   * running on macOS or Linux.
   * <p>
   * Rejects (on all platforms):
   * <ul>
   *   <li>Null, empty, or whitespace-only strings</li>
   *   <li>Strings longer than 255 characters</li>
   *   <li>"." and ".."</li>
   *   <li>NUL and other control characters (0x00-0x1F)</li>
   *   <li>Forward slash, backslash, and any of {@code < > : " | ? *}</li>
   *   <li>Reserved Windows device names (CON, PRN, AUX, NUL, COM0-9, LPT0-9),
   *       with or without an extension</li>
   *   <li>Names ending in {@code .} or space, since Windows would silently strip them</li>
   * </ul>
   * <p>
   * This is a syntactic check on the string itself; it does not verify that a file
   * with this name could actually be created (which depends on directory permissions,
   * disk space, prior occupant, etc.).
   *
   * @param fileName the candidate filename component (not a path)
   * @return {@code true} if the filename is valid across all supported platforms
   */
  public static boolean isFilenameValid(String fileName)
  {
    if (strNullOrBlank(fileName)) return false;
    if (fileName.length() > 255) return false;
    if (failsMinimalFilenameValidation(fileName)) return false;

    for (int ndx = 0; ndx < fileName.length(); ndx++)
    {
      char ch = fileName.charAt(ndx);

      if (ch < 0x20) return false;
      if (ch == '\\') return false;
      if ((ch == '<') || (ch == '>') || (ch == ':') || (ch == '"') || (ch == '|') || (ch == '?') || (ch == '*'))
        return false;
    }

    int dotNdx = fileName.indexOf('.');
    String base = (dotNdx < 0) ? fileName : fileName.substring(0, dotNdx);

    if (WINDOWS_RESERVED_DEVICE_NAMES.contains(base.toUpperCase(Locale.ROOT))) return false;

    char last = fileName.charAt(fileName.length() - 1);
    return (last != '.') && (last != ' ');
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Creates a directory by creating all nonexistent parent directories first.
   * Does not throw an exception if directory already exists.
   */
  public void createDirectories() throws IOException
  {
    Files.createDirectories(toPath());
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Creates a new directory.
   * @throws IOException if directory already exists or some other file system error occurs
   */
  public void createDirectory() throws IOException
  {
    Files.createDirectory(toPath());
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Rename or move this directory to the destination. Delegates to {@link #filesMove}, which
   * handles watcher stop/restart and FTS index notification. Does NOT evict from the
   * {@link FilePathRegistry} because the caller is expected to call
   * {@code path.assign()} which triggers {@code onSubtreeMoved()} to re-key HyperPath
   * associations under the new path.
   */
  public void renameDirectory(FilePath destFilePath) throws IOException
  {
    FileManager.setNeedRefresh();
    filesMove(getDirOnly(), destFilePath);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public void addDirContentsToSet(FilePathSet set) throws HyperDataException
  {
    try
    {
      Files.walkFileTree(getDirOnly().toPath(), new SimpleFileVisitor<>()
      {
        @Override public FileVisitResult visitFile(Path file, BasicFileAttributes attrs)
        {
          set.add(FilePath.of(file));
          return FileVisitResult.CONTINUE;
        }

        @Override public FileVisitResult visitFileFailed(Path file, IOException e)
        {
          return FileVisitResult.SKIP_SUBTREE;
        }

        @Override public FileVisitResult preVisitDirectory(Path dir, BasicFileAttributes attrs)
        {
          set.add(FilePath.of(dir));
          return FileVisitResult.CONTINUE;
        }
      });
    }
    catch (IOException e)
    {
      throw new HyperDataException(e);
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * On Windows, clears the DOS read-only attribute on this path before deletion or replacement.
   * OneDrive sets {@code FILE_ATTRIBUTE_READONLY} on synced files and directories as a sync-state
   * signal, which causes {@code RemoveDirectoryW}, {@code DeleteFileW}, and {@code MoveFileExW}
   * (with {@code MOVEFILE_REPLACE_EXISTING}) to fail with {@code ERROR_ACCESS_DENIED}. File Explorer
   * clears or ignores this attribute; this method makes programmatic file operations behave
   * consistently with Explorer.
   * <p>
   * On non-Windows systems this is a no-op. Errors are silently swallowed; if clearing fails,
   * the subsequent operation will produce its own diagnostic error.
   */
  public void clearReadOnlyOnWindows()
  {
    if (IS_OS_WINDOWS == false) return;

    try
    {
      DosFileAttributeView view = Files.getFileAttributeView(toPath(), DosFileAttributeView.class, LinkOption.NOFOLLOW_LINKS);
      if ((view != null) && view.readAttributes().isReadOnly())
        view.setReadOnly(false);
    }
    catch (IOException e)
    {
      // Best-effort: if clearing the attribute fails, the subsequent operation will produce its own error
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static final long RENAME_RETRY_DELAY_MS              = 250,
                            RENAME_RETRY_TIMEOUT_USER_MS       = IS_OS_WINDOWS ? 30_000 : 0,
                            RENAME_RETRY_TIMEOUT_UNATTENDED_MS = IS_OS_WINDOWS ? 90_000 : 0;

  /**
   * Replaces {@code destFilePath} with this (temporary) file using an atomic rename where
   * supported, with a non-atomic replace-existing fallback. On Windows, first clears the DOS
   * read-only attribute on {@code destFilePath} if set; OneDrive sets this bit on synced files
   * as a sync-state signal, which otherwise causes the rename to fail with
   * {@code ERROR_ACCESS_DENIED}.
   * <p>
   * This file should have been written with {@link #newOutputStreamForcedToDisk()}, so that a
   * power loss or system crash after the rename cannot leave the destination without its content.
   * <p>
   * The caller is responsible for deleting this file if this method throws.
   *
   * @param destFilePath the destination path to replace
   * @throws IOException if the rename fails
   */
  public void replaceFileAtomically(FilePath destFilePath) throws IOException
  {
    replaceFileAtomically(destFilePath, null);
  }

  /**
   * Same as {@link #replaceFileAtomically(FilePath)}, but accepts a callback
   * that is invoked the first time a retry is triggered by an
   * {@link AccessDeniedException}. The callback receives a status message
   * that the caller can surface in a progress dialog while the rename waits
   * out the conflict.
   *
   * @param destFilePath the destination path to replace
   * @param onRetry callback invoked once when retry begins, or {@code null}
   * @throws IOException if the rename fails
   */
  public void replaceFileAtomically(FilePath destFilePath, Consumer<String> onRetry) throws IOException
  {
    destFilePath.clearReadOnlyOnWindows();

    // Retry on AccessDeniedException to ride out temporary locks held by
    // other processes like cloud-sync, antivirus, or indexing that hold
    // the destination file open without FILE_SHARE_DELETE. Genuine
    // permission failures are distinguished by probing the parent directory's
    // writability and re-thrown immediately; see canObtainLock for the same
    // Files.isWritable distinction. Tries for 30 seconds if this computer is
    // attended, 90 seconds if unattended.

    long timeout = ((ui != null) && ui.isShuttingDown())
      ? RENAME_RETRY_TIMEOUT_UNATTENDED_MS
      : RENAME_RETRY_TIMEOUT_USER_MS;

    long deadline = System.currentTimeMillis() + timeout;
    Path src = toPath(), dest = destFilePath.toPath();
    boolean retryNotified = false;

    while (true)
    {
      try
      {
        try
        {
          Files.move(src, dest, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE);
        }
        catch (AtomicMoveNotSupportedException e)
        {
          Files.move(src, dest, StandardCopyOption.REPLACE_EXISTING);
        }

        return;
      }
      catch (AccessDeniedException e)
      {
        Path parent = dest.getParent();
        if ((parent != null) && (Files.isWritable(parent) == false)) throw e;

        if (System.currentTimeMillis() >= deadline) throw e;

        if ((retryNotified == false) && (onRetry != null))
        {
          onRetry.accept("Waiting for other process (possibly cloud sync) to release lock on file...");
          retryNotified = true;
        }

        // An interrupted wait means the operation was cancelled: propagate out of
        // the retry loop instead of continuing to the next attempt.

        if (sleepForMillis(RENAME_RETRY_DELAY_MS) == false) throw e;
      }
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Opens this file for writing, creating it or truncating it, and returns a stream whose
   * {@code close()} forces everything written to the storage device before it closes the file.
   * Closing the stream more than once is harmless.
   * <p>
   * A file that is about to be renamed over another one must be written this way. Otherwise,
   * after a power loss or system crash, the file system can have recorded the rename on disk but
   * not the data, leaving the destination the right size but full of zero bytes, with its
   * previous version already gone.
   *
   * @return the stream
   * @throws IOException if the file cannot be opened
   */
  @SuppressWarnings("resource")  // the returned stream owns the channel and closes it
  public OutputStream newOutputStreamForcedToDisk() throws IOException
  {
    FileChannel channel = FileChannel.open(toPath(), StandardOpenOption.CREATE, StandardOpenOption.TRUNCATE_EXISTING, StandardOpenOption.WRITE);

    return new FilterOutputStream(Channels.newOutputStream(channel))
    {
      @Override public void write(byte[] bytes, int offset, int length) throws IOException { out.write(bytes, offset, length); }

      @Override public void close() throws IOException
      {
        if (channel.isOpen() == false) return;

        try (channel)
        {
          channel.force(true);
        }
      }
    };
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Saves the content of the given {@code CharSequence} to this file atomically and returns
   * the MD5 checksum of the content.
   * <p>
   * The content is written to a sibling {@code .tmp} file first and forced to the storage device.
   * After a successful write, the temp file is moved to this path using an atomic rename where
   * supported, with a non-atomic replace-existing fallback. Writing to a temp file prevents cloud
   * sync clients (e.g. OneDrive, Dropbox) from ever seeing a partial file, and forcing it before
   * the rename keeps a power loss or system crash from leaving this file without its content (see
   * {@link #newOutputStreamForcedToDisk()}). The MD5 checksum is calculated while writing.
   *
   * @param charSequence the {@code CharSequence} containing the content to be saved
   * @param encoding the character set to use when writing
   * @return the MD5 checksum of the saved content as a hexadecimal string
   * @throws IOException if an I/O error occurs while writing to the file or performing the rename
   */
  public String saveCharSequenceAtomically(CharSequence charSequence, Charset encoding) throws IOException
  {
    return saveCharSequenceAtomically(charSequence, encoding, null);
  }

  /**
   * Same as {@link #saveCharSequenceAtomically(CharSequence, Charset)}, but
   * accepts a callback that is invoked the first time the atomic rename
   * triggers a retry due to an {@link AccessDeniedException}. The callback
   * receives a status message that the caller can surface in a progress
   * dialog while the rename waits out a cloud-sync conflict.
   *
   * @param charSequence the {@code CharSequence} containing the content to be saved
   * @param encoding the character set to use when writing
   * @param onRetry callback invoked once when retry begins, or {@code null}
   * @return the MD5 checksum of the saved content as a hexadecimal string
   * @throws IOException if an I/O error occurs while writing to the file or performing the rename
   */
  public String saveCharSequenceAtomically(CharSequence charSequence, Charset encoding, Consumer<String> onRetry) throws IOException
  {
    int bufLen = 65536;
    char[] charArray = new char[bufLen];

    MessageDigest md = newMessageDigest();

    FilePath tmpFilePath = getDirOnly().resolve(getNameOnly().toString() + ".tmp");

    try
    {
      try (OutputStream os = tmpFilePath.newOutputStreamForcedToDisk();
           DigestOutputStream dos = new DigestOutputStream(os, md);
           OutputStreamWriter writer = new OutputStreamWriter(dos, encoding))
      {
        for (int offsetIntoCS = 0; offsetIntoCS < charSequence.length(); offsetIntoCS += bufLen)
        {
          bufLen = Math.min(bufLen, charSequence.length() - offsetIntoCS);
          charSequence.getChars(offsetIntoCS, offsetIntoCS + bufLen, charArray, 0);
          writer.write(charArray, 0, bufLen);
        }
      }

      tmpFilePath.replaceFileAtomically(this, onRetry);
    }
    catch (IOException e)
    {
      FileDeletion.ofFile(tmpFilePath).nonInteractiveFailureOK().execute();
      throw e;
    }

    return digestHexStr(md);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Check whether this path can likely be moved or deleted without conflict.
   * <p>
   * On Windows, the behavior depends on whether this path is a file or directory:
   * <ul>
   *   <li><b>Regular files:</b> Attempts to open in read-write mode and acquire an
   *       exclusive lock via {@link FileChannel#tryLock()}. This catches the common
   *       case where an application holds the file open without
   *       {@code FILE_SHARE_DELETE}. Read-only files return {@code true} because the
   *       read-only attribute does not prevent moves or deletes on Windows.
   *       Sharing violations (file opened by another process) are distinguished
   *       from read-only files via {@link Files#isWritable(Path)}.</li>
   *   <li><b>Directories:</b> Performs a probe rename (rename to a temporary sibling
   *       name, then rename back). This detects directory-level locks such as a
   *       terminal window whose working directory is the folder. It does not detect
   *       locked files inside the directory; use {@link #findLockedFileInDir()} or
   *       {@link #anyOpenFilesInDir()} for that.</li>
   * </ul>
   * <p>
   * On POSIX systems (macOS, Linux), always returns {@code true} because open
   * file handles reference inodes rather than paths, so files and directories can
   * be moved or deleted while open.
   * <p>
   * This check is subject to TOCTOU races. It is a best-effort pre-check to
   * catch the common case, not a guarantee.
   * <p>
   * If the JVM crashes between the two renames of a directory probe, the
   * directory will be left with a {@link org.hypernomicon.Const#LOCK_PROBE_SUFFIX}
   * suffix. These leftovers are cleaned up at database load time by
   * {@code HyperDB.checkWhetherFoldersExist()}.
   *
   * @return true if the path appears unlocked
   * @throws IOException if an unexpected I/O error occurs (including failure to
   *         rename a directory back to its original name after a successful probe)
   */
  public boolean canObtainLock() throws IOException
  {
    if (IS_OS_WINDOWS == false) return true;

    if (exists() == false) return true;

    if (isDirectory())
    {
      // Probe-rename: rename to a temp sibling, then rename back.
      // If the rename fails, the directory is locked (e.g., terminal working directory).

      Path src = toPath(),
           tmp = src.resolveSibling(src.getFileName().toString() + LOCK_PROBE_SUFFIX + System.nanoTime());

      try
      {
        Files.move(src, tmp);
      }
      catch (IOException e)
      {
        return false;
      }

      try
      {
        Files.move(tmp, src);
      }
      catch (IOException e)
      {
        throw new IOException("Lock probe renamed \"" + src.getFileName()
          + "\" to \"" + tmp.getFileName() + "\" but could not rename back", e);
      }

      return true;
    }

    try (RandomAccessFile raFile = new RandomAccessFile(toFile(), "rw");
         FileChannel channel = raFile.getChannel(); FileLock lock = channel.tryLock())
    {
      if (lock == null)
        return false;
    }
    catch (FileNotFoundException e)
    {
      // RandomAccessFile("rw") throws FileNotFoundException for both read-only
      // files and sharing violations (another process has the file open).
      // Read-only files can still be moved/deleted on Windows; sharing
      // violations cannot. Files.isWritable checks the attribute, not the
      // sharing state, so it distinguishes the two.

      return (exists() == false) || (Files.isWritable(toPath()) == false);
    }

    return true;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Walks the directory tree and returns the first locked file found, or the
   * first locked directory if no locked file is found, or {@code null} if
   * everything is unlocked. On POSIX systems, always returns {@code null}.
   * <p>
   * Prefers reporting locked files over locked directories, since a locked
   * interior file also causes ancestor directories to fail the probe-rename.
   */
  public FilePath findLockedFileInDir()
  {
    if (IS_OS_WINDOWS == false)
      return null;

    // Phase 1: collect all paths (files and directories) in the tree

    List<FilePath> paths = new ArrayList<>();

    try
    {
      Files.walkFileTree(getDirOnly().toPath(), new SimpleFileVisitor<>()
      {
        @Override public FileVisitResult visitFile(Path file, BasicFileAttributes attrs)
        {
          paths.add(FilePath.of(file));
          return FileVisitResult.CONTINUE;
        }

        @Override public FileVisitResult preVisitDirectory(Path dir, BasicFileAttributes attrs)
        {
          paths.add(FilePath.of(dir));
          return FileVisitResult.CONTINUE;
        }

        @Override public FileVisitResult visitFileFailed(Path file, IOException e)
        {
          return FileVisitResult.SKIP_SUBTREE;
        }
      });
    }
    catch (IOException e)
    {
      return null;
    }

    // Phase 2: check each path with canObtainLock()

    FilePath firstLockedDir = null;

    for (FilePath filePath : paths)
    {
      try
      {
        if (filePath.canObtainLock() == false)
        {
          if (filePath.isFile())
            return filePath;

          if (firstLockedDir == null)
            firstLockedDir = filePath;
        }
      }
      catch (IOException e)
      {
        return null;
      }
    }

    return firstLockedDir;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public boolean anyOpenFilesInDir()
  {
    FilePath lockedPath = findLockedFileInDir();

    if (lockedPath == null)
      return false;

    errorPopup("Unable to obtain lock for path: " + lockedPath);
    return true;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Check if the given path is contained within this path's directory tree.
   * <p>
   * Returns true if {@code descendant} is a subpath (descendant) of this path.
   * For example, if this path is "/a/b" and descendant is "/a/b/c/d", returns true.
   * This is the inverse of {@link java.nio.file.Path#startsWith(Path)}.
   *
   * @param descendant the path to check
   * @return true if descendant is under this path (i.e., this path contains descendant)
   */
  public boolean contains(FilePath descendant)
  {
    // Use cached real paths when available

    Path thisReal = innerVal.getRealPath(),
         descendantReal = descendant.innerVal.getRealPath();

    if ((thisReal != null) && (descendantReal != null))
      return descendantReal.startsWith(thisReal);

    // Fallback for non-existent paths: use normalized absolute paths
    // Path.startsWith() is case-insensitive on Windows automatically

    Path thisNorm = toPath().toAbsolutePath().normalize(),
         descendantNorm = descendant.toPath().toAbsolutePath().normalize();

    return descendantNorm.startsWith(thisNorm);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public String toURLString()
  {
    String pathStr;

    try
    {
      pathStr = toURI().toURL().toExternalForm();
    }
    catch (MalformedURLException e)
    {
      return "";
    }

    if (pathStr.startsWith("file:/") && !pathStr.startsWith("file://"))
      pathStr = "file://" + pathStr.substring(5);

    return pathStr;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public boolean dirContainsAnyFiles() throws IOException
  {
    final MutableBoolean hasFiles = new MutableBoolean(false);

    Files.walkFileTree(getDirOnly().toPath(), new SimpleFileVisitor<>()
    {
      @Override public FileVisitResult visitFile(Path file, BasicFileAttributes attrs)
      {
        if (FilePath.of(file).isDirectory() == false)
          hasFiles.setTrue();

        return FileVisitResult.CONTINUE;
      }

      @Override public FileVisitResult visitFileFailed(Path file, IOException e)
      {
        return FileVisitResult.SKIP_SUBTREE;
      }

      @Override public FileVisitResult preVisitDirectory(Path dir, BasicFileAttributes attrs)
      {
        return FileVisitResult.CONTINUE;
      }
    });

    return hasFiles.booleanValue();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static final Set<String> TEMP_EXACT_NAMES = Set.of(".ds_store", ".dropbox", ".dropbox.cache", "thumbs.db", "desktop.ini");

  /**
   * Check whether a filename matches a known temporary/system file pattern. Used to exclude
   * such files from the registry and from FolderTreeWatcher event processing.
   *
   * @param filename the leaf filename to check (not a full path)
   * @return {@code true} if the filename matches a known temporary file pattern
   */
  public static boolean isTemporaryFile(String filename)
  {
    if (strNullOrEmpty(filename)) return false;

    String lower = filename.toLowerCase(Locale.ROOT);

    if (TEMP_EXACT_NAMES.contains(lower))
      return true;

    // Prefix patterns: Office lock files (~$), Dropbox/LibreOffice temp (.~), macOS resource forks (._ )

    if (lower.startsWith("~$") || lower.startsWith(".~") || lower.startsWith("._"))
      return true;

    // Suffix patterns

    return lower.endsWith(".tmp") || lower.endsWith(".temp");
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static final long MAX_SIZE_TO_READ_INTO_STRING_LIST = 500000;

  public List<String> readToStrList() throws IOException
  {
    if (size() > MAX_SIZE_TO_READ_INTO_STRING_LIST)
      throw new IOException("File is too large");

    return FileUtils.readLines(toFile(), Charset.defaultCharset());
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Reads a text file of unknown encoding (e.g. a user-supplied bibliography
   * file) into a list of lines, decoding with the charset chosen by
   * {@link org.hypernomicon.util.Util#detectCharset(byte[])}. Use this
   * rather than {@link #readToStrList()} only for foreign files; app-written
   * files should keep using the plain reader so they stay matched to their
   * writer's charset.
   */
  public List<String> readToStrListDetectEncoding() throws IOException
  {
    if (size() > MAX_SIZE_TO_READ_INTO_STRING_LIST)
      throw new IOException("File is too large");

    byte[] bytes = FileUtils.readFileToByteArray(toFile());

    return IOUtils.readLines(new ByteArrayInputStream(bytes), detectCharset(bytes));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

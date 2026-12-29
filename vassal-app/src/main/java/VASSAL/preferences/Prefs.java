/*
 *
 * Copyright (c) 2000-2003 by Rodney Kinney
 *
 * This library is free software; you can redistribute it and/or
 * modify it under the terms of the GNU Library General Public
 * License (LGPL) as published by the Free Software Foundation.
 *
 * This library is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
 * Library General Public License for more details.
 *
 * You should have received a copy of the GNU Library General Public
 * License along with this library; if not, copies are available
 * at http://www.opensource.org.
 */
package VASSAL.preferences;

import VASSAL.Info;
import VASSAL.build.module.WizardSupport;
import VASSAL.configure.BooleanConfigurer;
import VASSAL.configure.Configurer;
import VASSAL.configure.DirectoryConfigurer;
import VASSAL.configure.IntConfigurer;
import VASSAL.i18n.Resources;
import VASSAL.tools.ReadErrorDialog;

import java.io.BufferedInputStream;
import java.io.BufferedOutputStream;
import java.io.Closeable;
import java.io.File;
import java.io.FileNotFoundException;
import java.io.IOException;
import java.io.InputStream;
import java.io.OutputStream;
import java.io.RandomAccessFile;
import java.nio.channels.Channels;
import java.nio.channels.FileChannel;
import java.nio.channels.FileLock;
import java.nio.file.AtomicMoveNotSupportedException;
import java.nio.file.FileSystemException;
import java.nio.file.Files;
import java.nio.file.NoSuchFileException;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.nio.file.StandardOpenOption;
import java.util.HashMap;
import java.util.Map;
import java.util.Properties;

import org.apache.commons.io.FileUtils;
import org.apache.commons.lang3.SystemUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

/**
 * A set of preferences. Each set of preferences is identified by a name, and different sets may share a common editor,
 * which is responsible for writing the preferences to disk.
 * <br>See also:
 * <br>{@link VASSAL.build.module.GlobalOptions} - main nexus for preferences being added
 */
public class Prefs implements Closeable {
  private static final Logger logger = LoggerFactory.getLogger(Prefs.class);

  /** Preferences key for the directory containing modules */
  public static final String MODULES_DIR_KEY = "modulesDir"; //NON-NLS
  public static final String DISABLE_D3D = "disableD3d"; //NON-NLS
  public static final String DISABLE_OGL_FBO = "disableOGLFBO"; //NON-NLS
  public static final String BAD_DATA_AUDIT_TRAILS = "badDataAuditTrails"; //NON-NLS

  public static final String MAIN_WINDOW_REMEMBER = "mainWindowRemember"; //NON-NLS
  public static final String MAIN_WINDOW_HEIGHT = "mainWindowHeight"; //NON-NLS
  public static final String MAIN_WINDOW_WIDTH  = "mainWindowWidth";  //NON-NLS

  public static final String OVERRIDE_DEFAULT_FONT_SIZE = "overrideDefaultFontSize"; //NON-NLS

  public static final String TRANSLATABLE_SUPPORT = "translatableSupport"; //NON-NLS

  private static final int MOVE_ATTEMPTS = 20;
  private static final long MOVE_RETRY_MILLIS = 50;

  private static Prefs globalPrefs; // A Global Preferences object

  private final Map<String, Configurer> options = new HashMap<>();
  private final Properties storedValues = new Properties();
  private final PrefsEditor editor;
  private final File file;

  public Prefs(PrefsEditor editor, String name) {
    this(editor, new File(Info.getPrefsDir(), sanitize(name)));
  }

  protected Prefs(PrefsEditor editor, File file) {
    this.editor = editor;
    this.file = file;

    read();

    for (final String key : storedValues.stringPropertyNames()) {
      final String value = storedValues.getProperty(key);
      final Configurer c = options.get(key);
      if (c != null) {
        c.setValue(value);
      }
    }

    editor.addPrefs(this);
  }

  public PrefsEditor getEditor() {
    return editor;
  }

  public File getFile() {
    return file;
  }

  /** @return false -> overridden by GlobalPrefs */
  public boolean isDisableAutoWrite() {
    return false;
  }

  /** @param b - no action taken -> overridden by GlobalPrefs */
  public void setDisableAutoWrite(boolean b) {
  }

  public void addOption(Configurer o) {
    addOption(Resources.getString("Prefs.general_tab"), o); //$NON-NLS-1$
  }

  public void addOption(String category, Configurer o) {
    addOption(category, o, null);
  }

  /**
   * Add a configurable property to the preferences in the given category
   *
   * @param category
   *          the tab under which to add the Configurer's controls in the editor window. If null, do not add controls.
   *
   * @param prompt
   *          If non-null and the value was not read from the preferences file on initialization (i.e. first-time
   *          setup), prompt the user for an initial value
   */
  public synchronized void addOption(String category, Configurer o, String prompt) {
    if (o != null && options.get(o.getKey()) == null) {
      options.put(o.getKey(), o);
      final String val = storedValues.getProperty(o.getKey());
      if (val != null) {
        o.setValue(val);
        prompt = null;
      }
      if (category != null && o.getControls() != null) {
        editor.addOption(category, o, prompt);
      }
    }
  }

  public synchronized void setValue(String option, Object value) {
    options.get(option).setValue(value);
  }

  public synchronized Configurer getOption(String s) {
    return options.get(s);
  }

  /**
   * @param key Pref Key
   * @return the value of the preferences setting stored under key
   */
  public synchronized Object getValue(String key) {
    final Configurer c = options.get(key);
    return c == null ? null : c.getValue();
  }

  /**
   * Return the value of a given preference.
   *
   * @param key
   *          the name of the preference to retrieve
   * @return the value of this option read from the Preferences file at startup, or <code>null</code> if no value is
   *         undefined
   */
  public synchronized String getStoredValue(String key) {
    return storedValues.getProperty(key);
  }

  protected synchronized void read() {
    // We're not going to write, but you can't lock a non-writable FileChannel
    try (FileChannel lockChannel = openLockFile();
         FileLock processLock = lockChannel.lock(); // NOPMD
         RandomAccessFile raf = new RandomAccessFile(file, "rw")) {
      final FileChannel ch = raf.getChannel();
      try (FileLock lock = ch.lock(0, Long.MAX_VALUE, true)) { // NOPMD
        final InputStream in = new BufferedInputStream(Channels.newInputStream(ch));
        storedValues.clear();
        try {
          storedValues.load(in);
        }
        catch (IllegalArgumentException e) {
          // This happens if we have a corrupted prefs file, which is not
          // a very friendly exception for Properties.load() to throw when
          // doing I/O.
          throw new IOException("Corrupted prefs file", e);
        }
      }
    }
    catch (FileNotFoundException | NoSuchFileException e) {
      // First time for this module, not an error.
    }
    catch (IOException e) {
      ReadErrorDialog.errorNoI18N(e, file);
    }
  }

  /**
   * Copies the preferences file we are about to overwrite to {@code <name>.corrupted}, so that a
   * file nobody could parse is not simply discarded. It may hold settings the user would like
   * back, and it is the only evidence of what went wrong.
   *
   * <p>The copy is taken through the channel {@link #save} already has open on the file.
   *
   * <p>Best effort. Failing to keep the copy must not fail the save, which is the part that gets
   * the user working again.
   *
   * @param ch the locked channel on the preferences file, positioned anywhere
   */
  private void keepCorrupted(FileChannel ch) {
    final Path to = file.toPath().resolveSibling(file.getName() + ".corrupted"); //NON-NLS
    try {
      ch.position(0);
      try (OutputStream out = Files.newOutputStream(to)) {
        Channels.newInputStream(ch).transferTo(out);
      }
      logger.warn("Kept the unreadable preferences file as {}", to); //NON-NLS
    }
    catch (IOException e) {
      logger.warn("Could not keep a copy of the unreadable preferences file", e); //NON-NLS
    }
  }

  /**
   * Store this set of preferences
   */
  public synchronized void save() throws IOException {
    storedValues.clear();

    // ensure that the prefs dir exists
    if (!Info.getPrefsDir().exists()) {
      FileUtils.forceMkdir(Info.getPrefsDir());
    }

    // FileChannel.lock() protects against other processes, but throws when
    // this process already has the lock, which is why this method must be
    // synchronized.
    try (FileChannel lockChannel = openLockFile();
         FileLock processLock = lockChannel.lock()) { // NOPMD
      try (RandomAccessFile raf = new RandomAccessFile(file, "rw")) {
        final FileChannel ch = raf.getChannel();
        // Older versions of VASSAL lock the preferences file itself. A shared lock keeps them
        // from writing to it, without stopping ReadOnlyPrefs from reading it on Windows.
        try (FileLock lock = ch.lock(0, Long.MAX_VALUE, true)) { // NOPMD
          // read the old key-value pairs
          final InputStream in = new BufferedInputStream(Channels.newInputStream(ch));
          try {
            storedValues.load(in);
          }
          catch (IllegalArgumentException e) {
            // The file on disk is not a properties file, so there is nothing to merge with --- but
            // refusing to save would leave the user unable to change any preference for as long as
            // the bad file sat there, which is worse than losing whatever was in it. Keep a copy of
            // it and write the values we do have, replacing it with a readable file.
            logger.warn("Corrupted prefs file {}: rewriting it", file, e); //NON-NLS
            keepCorrupted(ch);
            storedValues.clear();
          }
        }
      }
      // the file must be closed by now: Windows will not replace an open file

      // merge in the current key-value pairs
      for (final Configurer c : options.values()) {
        final String val = c.getValueString();
        if (val != null) {
          storedValues.put(c.getKey(), val);
        }
      }

      // write back the key-value pairs
      replaceFile();
    }
    // channels and streams closed, locks released
  }

  /**
   * Opens the file which is locked while the preferences are read or written. The preferences
   * file cannot be used for this, as {@link #save} replaces it.
   */
  private FileChannel openLockFile() throws IOException {
    return FileChannel.open(
      file.toPath().resolveSibling(file.getName() + ".lock"), //NON-NLS
      StandardOpenOption.CREATE, StandardOpenOption.WRITE
    );
  }

  /**
   * Writes the stored values to a temporary file and then moves that over the preferences file,
   * so that losing power part way through leaves the old preferences intact.
   */
  private void replaceFile() throws IOException {
    // replace what a symbolic link points to, not the link
    final Path path = file.toPath();
    final Path target = Files.isSymbolicLink(path) ? path.toRealPath() : path;
    final Path tmp = target.resolveSibling(target.getFileName() + ".tmp"); //NON-NLS

    try {
      try (FileChannel ch = FileChannel.open(tmp, StandardOpenOption.CREATE,
             StandardOpenOption.TRUNCATE_EXISTING, StandardOpenOption.WRITE)) {
        final OutputStream out = new BufferedOutputStream(Channels.newOutputStream(ch));
        storedValues.store(out, null);
        out.flush();
        ch.force(true);
      }
      move(tmp, target);
    }
    finally {
      Files.deleteIfExists(tmp);
    }
  }

  private static void move(Path from, Path to) throws IOException {
    for (int attempt = 1;; ++attempt) {
      try {
        Files.move(from, to, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING);
        return;
      }
      catch (AtomicMoveNotSupportedException e) {
        Files.move(from, to, StandardCopyOption.REPLACE_EXISTING);
        return;
      }
      catch (FileSystemException e) {
        // Windows refuses to replace a file while anything (e.g., a virus scanner) has it open
        if (attempt >= MOVE_ATTEMPTS) {
          throw e;
        }
        try {
          Thread.sleep(MOVE_RETRY_MILLIS);
        }
        catch (InterruptedException ie) {
          Thread.currentThread().interrupt();
          throw e;
        }
      }
    }
  }

  /** Save these preferences and write to disk. */
  @Deprecated(since = "2021-02-15", forRemoval = true)
  public void write() throws IOException {
    save();
  }

  @Override
  public void close() throws IOException {
    save();
  }

  /**
   * A global set of preferences that exists independent of any individual module.
   *
   * @return the global <code>Prefs</code> object
   */
  public static synchronized Prefs getGlobalPrefs() {
    if (globalPrefs == null) {
      final PrefsEditor ed = new PrefsEditor();
      // The underscore prevents collisions with module prefs
      globalPrefs = new GlobalPrefs(ed, new File(Info.getPrefsDir(), "V_Global"));
    }

    return globalPrefs;
  }

  /**
   * Initialize visible Global Preferences that are shared between the
   * Module Manager and the Editor/Player.
   *
   */
  public static void initSharedGlobalPrefs() {
    getGlobalPrefs();

    final DirectoryConfigurer c =
      new DirectoryConfigurer(MODULES_DIR_KEY, null);
    c.setValue(new File(System.getProperty("user.home")));
    globalPrefs.addOption(null, c);

    final IntConfigurer overrideDefaultFontSize = new IntConfigurer(
        OVERRIDE_DEFAULT_FONT_SIZE,
        Resources.getString("Prefs.override_default_font_size"),
       0
    );
    globalPrefs.addOption(Resources.getString("Prefs.general_tab"), overrideDefaultFontSize);

    // Options to remember main window size
    final BooleanConfigurer windowRemember = new BooleanConfigurer(
      MAIN_WINDOW_REMEMBER,
      Resources.getString("Prefs.main_window"),
      Boolean.TRUE
    );
    globalPrefs.addOption(Resources.getString("Prefs.general_tab"), windowRemember);

    final IntConfigurer windowWidth = new IntConfigurer(
      MAIN_WINDOW_WIDTH,
      null,
      -1
    );
    globalPrefs.addOption(null, windowWidth);

    final IntConfigurer windowHeight = new IntConfigurer(
      MAIN_WINDOW_HEIGHT,
      null,
      -1
    );
    globalPrefs.addOption(null, windowHeight);

    if (SystemUtils.IS_OS_WINDOWS) {
      // Option to disable D3D pipeline
      final BooleanConfigurer d3dConf = new BooleanConfigurer(
        DISABLE_D3D,
        Resources.getString("Prefs.disable_d3d"),
        Boolean.FALSE
      );
      globalPrefs.addOption(Resources.getString("Prefs.compatibility_tab"), d3dConf);
    }
    else if (SystemUtils.IS_OS_MAC) {
      // Option to disable OpenGL FBOs
      // M1 Macs need FBOs disabled in OpenGL, at least until Metal in Java 17;
      // Intel Mac users probably want this turned off.
      final BooleanConfigurer oglfboConf = new BooleanConfigurer(
        DISABLE_OGL_FBO,
        Resources.getString("Prefs.disable_ogl_fbo"),
        "aarch64".equals(System.getProperty("os.arch"))
      );
      globalPrefs.addOption(Resources.getString("Prefs.compatibility_tab"), oglfboConf);
    }

    final BooleanConfigurer wizardConf = new BooleanConfigurer(
      WizardSupport.WELCOME_WIZARD_KEY,
      Resources.getString("WizardSupport.ShowWizard"),
      Boolean.TRUE
    );

    globalPrefs.addOption(wizardConf);

    final BooleanConfigurer auditConf = new BooleanConfigurer(
      BAD_DATA_AUDIT_TRAILS,
      Resources.getString("Prefs.expression_auditing"),
      Boolean.FALSE
    );

    globalPrefs.addOption(Resources.getString("Prefs.general_tab"), auditConf);
  }

  public static String sanitize(String str) {
    /*
      Java gives us no way of checking whether a string is a valid
      filename on the filesystem we're using. Filenames matching
      [0-9A-Za-z_]+ are safe pretty much everywhere. Any code point
      in [0-9A-Za-z] is passed through; every other code point c is
      escaped as "_hex(c)_". This mapping is a surjection and will
      produce filenames safe on every sane filesystem, so long as the
      input strings are not too long.
    */
    final StringBuilder sb = new StringBuilder();
    for (int i = 0; i < str.length(); ++i) {
      final int cp = str.codePointAt(i);
      if (('0' <= cp && cp <= '9') ||
          ('A' <= cp && cp <= 'Z') ||
          ('a' <= cp && cp <= 'z')) {
        sb.append((char) cp);
      }
      else {
        sb.append('_')
          .append(Integer.toHexString(cp).toUpperCase())
          .append('_');
      }
    }

    return sb.toString();
  }
}

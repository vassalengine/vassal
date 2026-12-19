/*
 *
 * Copyright (c) 2000-2008 by Rodney Kinney, Joel Uckelman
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
package VASSAL.launch;

import java.io.BufferedOutputStream;
import java.io.File;
import java.io.IOException;
import java.io.InputStream;
import java.io.ObjectOutputStream;
import java.io.PrintStream;
import java.io.RandomAccessFile;
import java.lang.reflect.InvocationTargetException;
import java.net.InetAddress;
import java.net.ServerSocket;
import java.net.Socket;
import java.net.UnknownHostException;
import java.nio.channels.FileChannel;
import java.nio.channels.FileLock;
import java.nio.channels.OverlappingFileLockException;
import java.nio.charset.Charset;
import java.nio.file.Files;
import java.nio.file.StandardOpenOption;
import java.util.List;

import javax.swing.JComboBox;
import javax.swing.JOptionPane;
import javax.swing.SwingUtilities;

import org.apache.commons.lang3.SystemUtils;

import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import VASSAL.Info;
import VASSAL.build.module.metadata.AbstractMetaData;
import VASSAL.build.module.metadata.ExtensionMetaData;
import VASSAL.build.module.metadata.MetaDataFactory;
import VASSAL.build.module.metadata.SaveMetaData;
import VASSAL.configure.BooleanConfigurer;
import VASSAL.configure.IntConfigurer;
import VASSAL.configure.LongConfigurer;
import VASSAL.i18n.Resources;
import VASSAL.i18n.TranslateVassalWindow;
import VASSAL.preferences.Prefs;
import VASSAL.tools.ErrorDialog;
import VASSAL.tools.lang.MemoryUtils;
import VASSAL.tools.logging.LoggedOutputStream;
import VASSAL.tools.menu.MacOSXMenuManager;
import VASSAL.tools.version.VersionUtils;

/**
 * Tracks recently-used modules and builds the main GUI window for
 * interacting with modules.
 *
 * @author rodneykinney
 * @since 3.1.0
 */
public class ModuleManager {
  private static final Logger logger =
    LoggerFactory.getLogger(ModuleManager.class);

  private static final String NEXT_VERSION_CHECK = "nextVersionCheck"; //NON-NLS
  private static final String AUTO_VERSION_CHECK = "autoVersionCheck"; //NON-NLS

  public static final String CONVERTER_MAXIMUM_HEAP = "converterMaximumHeap"; //$NON-NLS-1$
  public static final String TILER_MAXIMUM_HEAP = "tilerMaximumHeap"; //$NON-NLS-1$

  @Deprecated(since = "2022-02-25", forRemoval = true)
  public static final String MAXIMUM_HEAP = "maximumHeap"; //$NON-NLS-1$

  @Deprecated(since = "2020-10-21", forRemoval = true)
  public static final String INITIAL_HEAP = "initialHeap"; //$NON-NLS-1$

  private static FileLock acquireLock(FileChannel fc) throws IOException {
    try {
      return fc.lock();
    }
    catch (OverlappingFileLockException e) {
      throw new IOException(e);
    }
  }

  private static FileLock tryLock(FileChannel fc) throws IOException {
    try {
      return fc.tryLock();
    }
    catch (OverlappingFileLockException e) {
      throw new IOException(e);
    }
  }

  public static void main(String[] args) {
    // do this before the graphics subsystem fires up or it won't stick
    System.setProperty("swing.boldMetal", "false");

    try {
      Info.setConfig(new StandardConfig());
    }
    catch (IOException e) {
// FIXME: should be a dialog...
      System.err.println("VASSAL: " + e.getMessage()); //NON-NLS
      e.printStackTrace();
      System.exit(1);
    }

// FIXME: We need to catch more exceptions in main() and then exit in
// order to avoid situations where the main thread ends due to an uncaught
// exception, but there are other threads still running, and so VASSAL
// does not quit. For example, this can happen if an IllegalArgumentException
// is thrown here...

    // parse command-line arguments
    LaunchRequest lr = null;
    try {
      lr = LaunchRequest.parseArgs(args);
    }
    catch (LaunchRequestException e) {
// FIXME: should be a dialog...
      System.err.println("VASSAL: " + e.getMessage()); //NON-NLS
      e.printStackTrace();
      System.exit(1);
    }

    if (lr.mode == LaunchRequest.Mode.TRANSLATE) {
      // show the translation window in translation mode
      SwingUtilities.invokeLater(() -> {
        // FIXME: does this window exit on close?
        new TranslateVassalWindow(null).setVisible(true);
      });
      return;
    }

    //
    // How we start exactly one request server:
    //
    // To ensure that exactly one process acts as the request server, we
    // acquire a lock on the ~/VASSAL/key file, and then attempt to acquire
    // a lock on the ~/VASSAL/lock file. If we cannot lock ~/VASSAL/lock,
    // then there is already a server running; in that case, we read the
    // port number and security key from ~/VASSAL/key. If we can lock
    // ~/VASSAL/lock, then we start the server, write the port number and
    // key to ~/VASSAL/key, and continue to hold the lock on ~/VASSAL/lock.
    // Finally, we unlock ~/VASSAL/key and proceed to act as a client,
    // sending requests over localhost:port using the security key.
    //
    // The advantages of this method are:
    //
    // (1) No race conditions between processes started at the same time.
    // (2) No port collisions, because we don't use a predetermined port.
    //

    // Different versions of VASSAL can all co-exist, each with own
    // Module Manager
    final String ver = Info.getReportableVersion();

    final File keyfile = new File(Info.getConfDir(), "key-" + ver);
    final File lockfile = new File(Info.getConfDir(), "lock-" + ver);

    int port = 0;
    long key = 0;

    try (RandomAccessFile kraf = new RandomAccessFile(keyfile, "rw")) {
      // acquire an exclusive lock on the key file
      try (FileLock klock = acquireLock(kraf.getChannel())) { // NOPMD
        // determine whether we are the server or a client

        // Note: We purposely keep lout open in the case where we are the
        // server, because closing lout will release the lock.
        final FileChannel lout = FileChannel.open(lockfile.toPath(), StandardOpenOption.WRITE, StandardOpenOption.CREATE);
        final FileLock lock = tryLock(lout);

        if (lock != null) {
          // we have the lock, so we will be the request server

          // Don't start a new Module Manager for update requests; update
          // requests are intended to be relayed to a Module Manager which
          // is already running.
          if (lr.mode == LaunchRequest.Mode.UPDATE_MOD ||
              lr.mode == LaunchRequest.Mode.UPDATE_EXT ||
              lr.mode == LaunchRequest.Mode.UPDATE_GAME) {
            return;
          }

          // bind to an available port on the loopback device
          final ServerSocket serverSocket =
            new ServerSocket(0, 0, InetAddress.getByName(null));

          // write the port number where we listen to the key file
          port = serverSocket.getLocalPort();
          kraf.writeInt(port);

          // create new security key and write it to the key file
          key = (long) (Math.random() * Long.MAX_VALUE);
          kraf.writeLong(key);

          // create a new Module Manager
          new ModuleManager(serverSocket, key, lout, lock);
        }
        else {
          // we do not have the lock, so we will be a request client
          lout.close();

          // read the port number we will connect to from the key file
          port = kraf.readInt();

          // read the security key from the key file
          key = kraf.readLong();
        }
      }
    }
    catch (IOException e) {
// FIXME: should be a dialog...
      System.err.println("VASSAL: IO error"); //NON-NLS
      e.printStackTrace();
      System.exit(1);
    }
    // lock on the key file is released

    lr.key = key;

    // pass launch parameters on to the ModuleManager via the socket
    try (Socket clientSocket = new Socket((String) null, port);
         ObjectOutputStream out = new ObjectOutputStream(
           new BufferedOutputStream(clientSocket.getOutputStream()))) {

      out.writeObject(lr);
      out.flush();

      try (InputStream in = clientSocket.getInputStream()) {
        in.transferTo(System.err);
      }
    }
    catch (UnknownHostException e) {
      logger.error("VASSAL: Unable to open socket for loopback device", e); //NON-NLS
      System.exit(1);
    }
    catch (IOException e) {
// FIXME: should be a dialog...
      logger.error("VASSAL: Problem with socket on port {}", port, e); //NON-NLS
      System.exit(1);
    }
  }

  private static ModuleManager instance = null;

  public static ModuleManager getInstance() {
    return instance;
  }

  private final long key;

  private final FileChannel lout;
  private final FileLock lock;

  public ModuleManager(ServerSocket serverSocket, long key,
                       FileChannel lout, FileLock lock)
                                                           throws IOException {
    if (instance != null) throw new IllegalStateException();
    instance = this;

    this.key = key;

    // we hang on to these to prevent the lock from being lost
    this.lout = lout;
    this.lock = lock;

    // truncate the errorLog
    final File errorLog = Info.getErrorLogPath();
    Files.newOutputStream(errorLog.toPath()).close();

    final StartUp start = SystemUtils.IS_OS_MAC ?
      new ModuleManagerMacOSXStartUp() : new StartUp();

    start.startErrorLog();

    // log everything which comes across our stderr
    System.setErr(new PrintStream(new LoggedOutputStream(), true, Charset.defaultCharset()));

    Thread.setDefaultUncaughtExceptionHandler(new ExceptionHandler());

    start.initSystemProperties();

    if (SystemUtils.IS_OS_MAC) new MacOSXMenuManager();
    else new ModuleManagerMenuManager();

    new CustomVmOptions().ensureCustomVmOptionsFileExistsInConfDir();

    SwingUtilities.invokeLater(this::launch);

    // Safe to listen on the socket now: launch() is already queued on the EDT
    // and builds the window, and a request arriving here is handed to the EDT
    // with invokeAndWait, so it cannot be served before launch() has run.
    final Thread socketListener = new Thread(
      new ModuleManagerSocketListener(serverSocket, obj -> execute(obj)),
      "socket listener"
    );
    socketListener.setDaemon(true);
    socketListener.start();

    final Prefs globalPrefs = Prefs.getGlobalPrefs();
    updateCheck(globalPrefs);
    converterHeapSetup(globalPrefs);
    tilerHeapSetup(globalPrefs);
  }

  private void updateCheck(Prefs globalPrefs) {
    // determine when we should next check on the current version of VASSAL
    final LongConfigurer nextVersionCheckConfig =
      new LongConfigurer(NEXT_VERSION_CHECK, null, -1L);
    globalPrefs.addOption(null, nextVersionCheckConfig);

    final BooleanConfigurer autoVersionCheck = new BooleanConfigurer(
      AUTO_VERSION_CHECK,
      Resources.getString("GlobalOptions.auto_version_check"),  //$NON-NLS-1$
      true
    );
    globalPrefs.addOption(Resources.getString("Prefs.general_tab"), autoVersionCheck); //NON-NLS

    if (!autoVersionCheck.getValueBoolean()) {
      return;
    }

    long nextVersionCheck = nextVersionCheckConfig.getLongValue(-1L);
    if (nextVersionCheck < System.currentTimeMillis()) {
      new UpdateCheckRequest().execute();
    }

    // set the time for the next version check
    if (nextVersionCheck == -1L) {
      // this was our first check; randomly check after 0-5 days to
      // to spread version checks evenly over a 5-day period
      nextVersionCheck = System.currentTimeMillis() +
                         (long) (Math.random() * 5 * 86400000);
    }
    else {
      // check again in 5 days
      nextVersionCheck += 5 * 86400000;
    }

    nextVersionCheckConfig.setValue(nextVersionCheck);
  }

  private void tilerHeapSetup(Prefs globalPrefs) {
    long physMemory = MemoryUtils.getPhysicalMemory();
    physMemory = physMemory <= 0 ? 4096 : physMemory >> 20;

    // the maximum heap size for the tiler
    final IntConfigurer maxHeapConf = new IntConfigurer(
      TILER_MAXIMUM_HEAP,
      Resources.getString("GlobalOptions.maximum_heap"),  //$NON-NLS-1$
      (int)(3*physMemory/4)
    );
    globalPrefs.addOption(
      Resources.getString("Prefs.tiler_tab"), //NON-NLS
      maxHeapConf
    );
  }

  private void converterHeapSetup(Prefs globalPrefs) {
    // the maximum heap size for the module converter
    final IntConfigurer maxHeapConf = new IntConfigurer(
      CONVERTER_MAXIMUM_HEAP,
      Resources.getString("GlobalOptions.maximum_heap"),  //$NON-NLS-1$
      512
    );
    globalPrefs.addOption(
      Resources.getString("Prefs.converter_tab"),  //NON-NLS
      maxHeapConf
    );
  }

  public void shutDown() throws IOException {
    lock.release();
    lout.close();
  }

  protected void launch() {
    logger.info("Manager"); //NON-NLS
    final ModuleManagerWindow window = ModuleManagerWindow.getInstance();
    window.setVisible(true);

    final boolean isFirstTime = !Info.getPrefsDir().exists();

    if (isFirstTime) new FirstTimeDialog(window).setVisible(true);
  }

  protected String execute(Object req) {
    if (req instanceof LaunchRequest) {
      final LaunchRequest lr = (LaunchRequest) req;

      if (lr.key != key) {
// FIXME: translate
        return "incorrect key"; //NON-NLS
      }

      final LaunchRequestHandler handler = new LaunchRequestHandler(lr);
      try {
        SwingUtilities.invokeAndWait(handler);
      }
      catch (InterruptedException e) {
        return "interrupted";   // FIXME //NON-NLS
      }
      catch (InvocationTargetException e) {
        ErrorDialog.bug(e);
        return null;
      }

      return handler.getResult();
    }
    else {
      return "unrecognized command";  // FIXME //NON-NLS
    }
  }

  /**
   * Open files handed to VASSAL by the desktop, e.g. from the macOS Finder.
   * Modules, saves and logs open as they would with <code>--load</code>;
   * a save or log needs its module to be in the Module Manager.
   * An extension is offered to its module instead.
   *
   * @param files the files to open
   */
  public void openFiles(List<File> files) {
    // Run on the EDT. A file opened at start up can arrive before
    // ModuleManager.launch() has run; ModuleManagerWindow.getInstance()
    // then creates the window, and launch() shows that same window.
    SwingUtilities.invokeLater(() -> {
      for (final File f : files) {
        openFile(f.getAbsoluteFile());
      }
    });
  }

  private static void openFile(File file) {
    logger.info("Opening {} from the desktop", file); //NON-NLS

    // the command line has no way to install an extension, so handle
    // extensions here rather than through LaunchRequest
    final AbstractMetaData fileData = MetaDataFactory.buildMetaData(file);
    if (fileData instanceof ExtensionMetaData) {
      installExtension(file, (ExtensionMetaData) fileData);
      return;
    }

    final LaunchRequest lr;
    try {
      // classify the file exactly as the command line would
      lr = LaunchRequest.parseArgs(new String[] { "--load", file.getPath() }); //NON-NLS
    }
    catch (LaunchRequestException ex) {
      logger.warn("Cannot open {}: {}", file, ex.getMessage()); //NON-NLS
      ErrorDialog.show("Error.open_file_failed", file.getName(), ex.getMessage()); //NON-NLS
      return;
    }

    if (lr.module == null && lr.game != null) {
      // a save or log: it needs its module to be in the Module Manager
      final AbstractMetaData data = MetaDataFactory.buildMetaData(lr.game);
      final String moduleName = data instanceof SaveMetaData ?
        ((SaveMetaData) data).getModuleName() : null;
      if (moduleName == null || moduleName.isEmpty() ||
          ModuleManagerWindow.getInstance().getModuleByName(moduleName) == null) {
        logger.warn("No module found for {}", file); //NON-NLS
        ErrorDialog.show("Error.open_file_no_module", file.getName(), //NON-NLS
          moduleName == null || moduleName.isEmpty() ? "?" : moduleName);
        return;
      }
    }

    final LaunchRequestHandler handler = new LaunchRequestHandler(lr);
    handler.run();

    final String result = handler.getResult();
    if (result != null) {
      logger.warn("Cannot open {}: {}", file, result); //NON-NLS
      ErrorDialog.show("Error.open_file_failed", file.getName(), result); //NON-NLS
    }
  }

  /**
   * An extension opened from the Finder: offer to add it to its module,
   * as Add Extension... in the Module Manager does, and to play that
   * module with it. The file is copied, so the original stays put.
   */
  private static void installExtension(File file, ExtensionMetaData ext) {
    final String moduleName = ext.getModuleName();
    final ModuleManagerWindow window = ModuleManagerWindow.getInstance();

    // a universal extension works with any module
    final List<File> modules = window.getModulesByName(
      ext.isUniversal() ? null : moduleName);
    if (modules.isEmpty()) {
      logger.warn("No module found for {}", file); //NON-NLS
      ErrorDialog.show("Error.open_file_no_module", file.getName(), //NON-NLS
        moduleName == null || moduleName.isEmpty() ? "?" : moduleName);
      return;
    }

    window.toFront();

    // Preselect the newest version the extension was built for or later;
    // extensions only warn when the module is older than that.
    // A universal extension can go anywhere, but usually names its module.
    final List<File> named = ext.isUniversal() ?
      window.getModulesByName(moduleName == null ? "" : moduleName) : modules;
    final String builtFor = ext.getModuleVersion();
    File preferred = null;
    File newest = null;
    for (final File m : named) {
      final String v = window.getModuleVersion(m);
      if (newest == null ||
          VersionUtils.compareVersions(v, window.getModuleVersion(newest)) > 0) {
        newest = m;
      }
      if ((builtFor == null || builtFor.isEmpty() ||
           VersionUtils.compareVersions(v, builtFor) >= 0) &&
          (preferred == null ||
           VersionUtils.compareVersions(v, window.getModuleVersion(preferred)) > 0)) {
        preferred = m;
      }
    }
    if (preferred == null) {
      preferred = newest == null ? modules.get(0) : newest;
    }

    final String[] labels = new String[modules.size()];
    for (int i = 0; i < labels.length; i++) {
      final File m = modules.get(i);
      labels[i] = Resources.getString("ModuleManager.open_extension_module", //NON-NLS
        m.getName(), window.getModuleVersion(m));
    }
    final JComboBox<String> choice = new JComboBox<>(labels);
    choice.setSelectedIndex(modules.indexOf(preferred));

    final Object message = modules.size() == 1 ?
      Resources.getString("ModuleManager.open_extension_add", //NON-NLS
        file.getName(), labels[0]) :
      new Object[] {
        Resources.getString("ModuleManager.open_extension_choose", //NON-NLS
          file.getName()),
        choice
      };

    final String addAndPlay =
      Resources.getString("ModuleManager.open_extension_add_and_play"); //NON-NLS
    final String add = Resources.getString("ModuleManager.open_extension_add_only"); //NON-NLS
    final String cancel = Resources.getString("General.cancel"); //NON-NLS
    final Object[] options = { addAndPlay, add, cancel };

    final int answer = JOptionPane.showOptionDialog(
      window, message,
      Resources.getString("ModuleManager.open_extension_title"), //NON-NLS
      JOptionPane.DEFAULT_OPTION, JOptionPane.QUESTION_MESSAGE,
      null, options, add);
    if (answer != 0 && answer != 1) {
      return;
    }

    final File module = modules.get(Math.max(0, choice.getSelectedIndex()));
    logger.info("Extension {}: {} chosen, answer {}", file, module, options[answer]); //NON-NLS

    // a universal extension may be added to any module, but say so when
    // it wasn't built for the one chosen
    if (ext.isUniversal() && moduleName != null && !moduleName.isEmpty() &&
        !named.contains(module) &&
        JOptionPane.showConfirmDialog(
          window,
          Resources.getString("ModuleManager.open_extension_other_module", //NON-NLS
            file.getName(), moduleName, module.getName()),
          Resources.getString("ModuleManager.open_extension_title"), //NON-NLS
          JOptionPane.OK_CANCEL_OPTION,
          JOptionPane.WARNING_MESSAGE) != JOptionPane.OK_OPTION) {
      return;
    }

    final File dir = window.getExtensionsDirectory(module);
    final File target = dir == null ? null : new File(dir, file.getName());
    if (target != null && target.exists() &&
        !target.getAbsoluteFile().equals(file.getAbsoluteFile()) &&
        JOptionPane.showConfirmDialog(
          window,
          Resources.getString("ModuleManager.open_extension_replace", //NON-NLS
            file.getName(), module.getName()),
          Resources.getString("ModuleManager.open_extension_title"), //NON-NLS
          JOptionPane.OK_CANCEL_OPTION,
          JOptionPane.QUESTION_MESSAGE) != JOptionPane.OK_OPTION) {
      return;
    }

    try {
      window.installExtension(module, file);
    }
    catch (IOException ex) {
      logger.warn("Cannot add {} to {}", file, module, ex); //NON-NLS
      ErrorDialog.show("Error.open_file_failed", file.getName(), ex.getMessage()); //NON-NLS
      return;
    }

    if (answer == 0) {
      if (AbstractLaunchAction.isInUse(module) ||
          AbstractLaunchAction.isEditing(module)) {
        // a running module only loads extensions when it starts
        JOptionPane.showMessageDialog(
          window,
          Resources.getString("ModuleManager.open_extension_running", //NON-NLS
            file.getName(), module.getName()),
          Resources.getString("ModuleManager.open_extension_title"), //NON-NLS
          JOptionPane.INFORMATION_MESSAGE);
      }
      else {
        new Player.LaunchAction(window, module).actionPerformed(null);
      }
    }
  }
}

/*
 *
 * Copyright (c) 2008 by Joel Uckelman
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

import java.awt.Desktop;

public class ModuleManagerMacOSXStartUp extends MacOSXStartUp {
  @Override
  public void initSystemProperties() {
    super.initSystemProperties();
    setupApplicationListeners();
  }

  /**
   * Handle files opened from the Finder (double-click, drag onto the
   * Dock icon, "Open With", or <code>open file.vmod</code>). macOS
   * delivers these as Apple Events rather than as command-line arguments,
   * both when VASSAL is started by the open and when it is already running.
   */
  protected void setupApplicationListeners() {
    final Desktop app = Desktop.getDesktop();
    app.setOpenFileHandler(e -> ModuleManager.getInstance().openFiles(e.getFiles()));
  }
}

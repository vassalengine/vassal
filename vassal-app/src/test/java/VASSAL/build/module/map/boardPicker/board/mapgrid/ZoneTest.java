/*
 * Copyright 2026 Vassal Development Team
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

package VASSAL.build.module.map.boardPicker.board.mapgrid;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.awt.datatransfer.Clipboard;
import java.awt.datatransfer.StringSelection;
import java.awt.datatransfer.Transferable;

import org.junit.jupiter.api.Test;

public class ZoneTest {
  private static final IllegalStateException BUSY = new IllegalStateException("cannot open system clipboard");

  /**
   * Windows refuses the clipboard to everyone else while one program has it open.
   */
  @Test
  public void pastingFromABusyClipboardGetsNothing() {
    final Clipboard clipboard = mock(Clipboard.class);
    when(clipboard.getContents(any())).thenThrow(BUSY);

    assertNull(Zone.Editor.getContents(clipboard));
  }

  @Test
  public void copyingToABusyClipboardIsReportedAsNotDone() {
    final Clipboard clipboard = mock(Clipboard.class);
    doThrow(BUSY).when(clipboard).setContents(any(), any());

    assertFalse(Zone.Editor.setContents(clipboard, new StringSelection("0,0 10,0 10,10")));
  }

  @Test
  public void aFreeClipboardIsReadAndWritten() {
    final Clipboard clipboard = new Clipboard("test");
    final Transferable coords = new StringSelection("0,0 10,0 10,10");

    assertTrue(Zone.Editor.setContents(clipboard, coords));
    assertSame(coords, Zone.Editor.getContents(clipboard));
  }
}

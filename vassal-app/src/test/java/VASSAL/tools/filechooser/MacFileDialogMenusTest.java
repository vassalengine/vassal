/*
 *
 * Copyright (c) 2026 by The VASSAL Development Team
 *
 * This library is free software; you can redistribute it and/or
 * modify it under the terms of the GNU Library General Public
 * License (LGPL) as published by the Free Software Foundation.
 *
 * This library is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU Library General Public License for more details.
 *
 * You should have received a copy of the GNU Library General Public
 * License along with this library; if not, copies are available
 * at http://www.opensource.org.
 */

package VASSAL.tools.filechooser;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotSame;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.awt.Component;
import java.awt.event.InputEvent;
import java.awt.event.KeyEvent;
import java.util.List;

import javax.swing.JMenu;
import javax.swing.JMenuBar;
import javax.swing.JMenuItem;
import javax.swing.KeyStroke;

import VASSAL.i18n.Resources;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

/**
 * The Swing bookkeeping of {@link MacFileDialogMenus}, which needs neither
 * macOS nor a display. If this goes wrong, a key typed in a file dialog can
 * reach the menus again, as in #11559, or the menus are left broken after
 * the dialog closes.
 */
public class MacFileDialogMenusTest {

  private static final KeyStroke DELETE = KeyStroke.getKeyStroke(KeyEvent.VK_DELETE, 0);
  private static final KeyStroke SAVE = KeyStroke.getKeyStroke(KeyEvent.VK_S, InputEvent.META_DOWN_MASK);
  private static final KeyStroke NESTED = KeyStroke.getKeyStroke(KeyEvent.VK_N, InputEvent.META_DOWN_MASK);

  private JMenuBar bar;
  private JMenu file;
  private JMenu edit;
  private JMenu tools;
  private JMenuItem save;
  private JMenuItem delete;
  private JMenuItem nested;

  @BeforeEach
  public void setUp() {
    bar = new JMenuBar();

    file = new JMenu("File"); //NON-NLS
    save = new JMenuItem("Save"); //NON-NLS
    save.setAccelerator(SAVE);
    file.add(save);
    final JMenu sub = new JMenu("Recent"); //NON-NLS
    nested = new JMenuItem("Nested"); //NON-NLS
    nested.setAccelerator(NESTED);
    sub.add(nested);
    file.add(sub);

    edit = new JMenu(Resources.getString("General.edit")); //NON-NLS
    delete = new JMenuItem("Delete"); //NON-NLS
    delete.setAccelerator(DELETE);
    edit.add(delete);

    tools = new JMenu("Tools"); //NON-NLS

    bar.add(file);
    bar.add(edit);
    bar.add(tools);
  }

  @Test
  public void stripsAndRestoresShortcutsIncludingSubmenus() {
    final MacFileDialogMenus m = new MacFileDialogMenus();
    m.suspend(List.of(bar), false);

    assertNull(save.getAccelerator());
    assertNull(nested.getAccelerator());
    assertNull(delete.getAccelerator());
    assertFalse(file.isEnabled());
    assertFalse(edit.isEnabled());
    assertFalse(tools.isEnabled());

    m.restore();

    assertSame(SAVE, save.getAccelerator());
    assertSame(NESTED, nested.getAccelerator());
    assertSame(DELETE, delete.getAccelerator());
    assertTrue(file.isEnabled());
    assertTrue(edit.isEnabled());
    assertTrue(tools.isEnabled());
  }

  @Test
  public void leavesAMenuDisabledThatWasDisabledBefore() {
    tools.setEnabled(false);

    final MacFileDialogMenus m = new MacFileDialogMenus();
    m.suspend(List.of(bar), false);
    m.restore();

    assertFalse(tools.isEnabled());
  }

  @Test
  public void standsInForTheEditMenuAndPutsItBackAtItsIndex() {
    final MacFileDialogMenus m = new MacFileDialogMenus();
    m.suspend(List.of(bar), true);

    assertEquals(3, bar.getMenuCount());
    final JMenu standIn = bar.getMenu(1);
    assertNotSame(edit, standIn);
    assertEquals(edit.getText(), standIn.getText());
    assertEquals(4, standIn.getItemCount());
    assertTrue(standIn.isEnabled());
    for (int i = 0; i < standIn.getItemCount(); ++i) {
      assertTrue(standIn.getItem(i).getAccelerator() != null);
    }

    m.restore();

    assertEquals(3, bar.getMenuCount());
    assertSame(file, bar.getMenu(0));
    assertSame(edit, bar.getMenu(1));
    assertSame(tools, bar.getMenu(2));
    assertTrue(edit.isEnabled());
    assertSame(DELETE, delete.getAccelerator());
  }

  @Test
  public void addsAnEditMenuAfterFileWhenThereIsNone() {
    bar.remove(edit);

    final MacFileDialogMenus m = new MacFileDialogMenus();
    m.suspend(List.of(bar), true);

    assertEquals(3, bar.getMenuCount());
    assertEquals(edit.getText(), bar.getMenu(1).getText());

    m.restore();

    assertEquals(2, bar.getMenuCount());
    assertSame(file, bar.getMenu(0));
    assertSame(tools, bar.getMenu(1));
  }

  @Test
  public void unwindsNestedSuspends() {
    final MacFileDialogMenus outer = new MacFileDialogMenus();
    outer.suspend(List.of(bar), true);
    final JMenu outerEdit = bar.getMenu(1);
    final KeyStroke outerCut = outerEdit.getItem(0).getAccelerator();

    final MacFileDialogMenus inner = new MacFileDialogMenus();
    inner.suspend(List.of(bar), true);
    assertNotSame(outerEdit, bar.getMenu(1));

    inner.restore();

    assertSame(outerEdit, bar.getMenu(1));
    assertTrue(outerEdit.isEnabled());
    assertSame(outerCut, outerEdit.getItem(0).getAccelerator());
    assertNull(save.getAccelerator());
    assertFalse(file.isEnabled());

    outer.restore();

    assertSame(edit, bar.getMenu(1));
    assertSame(SAVE, save.getAccelerator());
    assertSame(DELETE, delete.getAccelerator());
    assertTrue(file.isEnabled());
    assertTrue(edit.isEnabled());
  }

  @Test
  public void handlesMoreThanOneMenuBar() {
    final JMenuBar other = new JMenuBar();
    final JMenu otherEdit = new JMenu(edit.getText());
    other.add(new JMenu("File")); //NON-NLS
    other.add(otherEdit);

    final MacFileDialogMenus m = new MacFileDialogMenus();
    m.suspend(List.of(bar, other), true);
    m.restore();

    assertSame(edit, bar.getMenu(1));
    assertSame(otherEdit, other.getMenu(1));
    assertEquals(2, other.getMenuCount());
  }

  @Test
  public void restoreUndoesAPartialSuspend() {
    // A third menu that throws when it is looked into, part-way through
    final JMenu broken = new JMenu("Broken") { //NON-NLS
      private static final long serialVersionUID = 1L;

      @Override
      public Component[] getMenuComponents() {
        throw new IllegalStateException("test"); //NON-NLS
      }
    };
    bar.remove(tools);
    bar.add(broken);

    final MacFileDialogMenus m = new MacFileDialogMenus();
    try {
      m.suspend(List.of(bar), true);
    }
    catch (IllegalStateException expected) {
      // as FileChooser.showModal would see it
    }
    finally {
      m.restore();
    }

    assertSame(SAVE, save.getAccelerator());
    assertSame(DELETE, delete.getAccelerator());
    assertTrue(file.isEnabled());
    assertTrue(edit.isEnabled());
    assertSame(edit, bar.getMenu(1));
  }
}

package VASSAL.build.module.gamepieceimage;

import VASSAL.build.AbstractConfigurable;
import VASSAL.build.Buildable;
import VASSAL.build.module.documentation.HelpFile;
import VASSAL.configure.Configurer;
import VASSAL.i18n.Resources;

import java.awt.Color;
import java.util.ArrayList;
import java.util.List;

import org.w3c.dom.Element;
import org.w3c.dom.Node;

/*
 *
 * Copyright (c) 2005 by Rodney Kinney, Brent Easton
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

/**
 * Container for definitions of Generic Counter Definitions.
 * Actual definition is in inner class {@link GamePieceLayout}
 */
public class GamePieceImageDefinitions extends AbstractConfigurable {

  protected static GamePieceImageDefinitions instance;
  protected GamePieceLayoutsContainer definitions;
  protected ColorManager colors;
  protected FontManager fonts;

  protected static final Color DEFAULT_COLOR  = Color.WHITE;

  public GamePieceImageDefinitions() {
    instance = this;
  }

  public static GamePieceImageDefinitions getInstance() {
    return instance;
  }

  @Override
  public void build(Element e) {
    putManagersFirst(e);
    super.build(e);

    if (colors == null) {
      addChild(new ColorManager());
      colors.build(null);
    }
    if (fonts == null) {
      addChild(new FontManager());
      fonts.build(null);
    }
    if (definitions == null) addChild(new GamePieceLayoutsContainer());

  }

  /**
   * Moves the ColorManager and FontManager ahead of everything else in the
   * buildFile element, so that they are built first. A Game Piece Image reads
   * its colours as it is built, and is drawn then too -- in the Editor, into
   * the module archive. A manager which came after the images was built too
   * late to be asked, and every colour it defines was drawn black.
   *
   * <p>The managers keep their own order, and a buildFile which already has
   * them first is left exactly as it is.</p>
   *
   * @param e the buildFile element, or null for a new component
   */
  static void putManagersFirst(Element e) {
    if (e == null) {
      return;
    }

    Node firstOther = null;
    final List<Node> late = new ArrayList<>();

    for (Node n = e.getFirstChild(); n != null; n = n.getNextSibling()) {
      if (n.getNodeType() != Node.ELEMENT_NODE) {
        continue;
      }

      final String tag = ((Element) n).getTagName();
      if (ColorManager.class.getName().equals(tag) ||
          FontManager.class.getName().equals(tag)) {
        if (firstOther != null) {
          late.add(n);
        }
      }
      else if (firstOther == null) {
        firstOther = n;
      }
    }

    for (final Node n : late) {
      e.insertBefore(n, firstOther);
    }
  }

  private void addChild(Buildable b) {
    add(b);
    b.addTo(this);
  }

  @Override
  public String[] getAttributeDescriptions() {
    return new String[0];
  }

  @Override
  public Class<?>[] getAttributeTypes() {
    return new Class<?>[0];
  }

  @Override
  public String[] getAttributeNames() {
    return new String[0];
  }

  @Override
  public String getAttributeValueString(String key) {
    return null;
  }

  @Override
  public void setAttribute(String key, Object value) {
  }

  @Override
  public Configurer getConfigurer() {
    return null;
  }

  @Override
  public void addTo(Buildable parent) {
    setAllAttributesUntranslatable();
  }

  @Override
  public Class<?>[] getAllowableConfigureComponents() {
    return new Class<?>[] {
      GamePieceLayoutsContainer.class,
      ColorManager.class,
      FontManager.class};
  }

  public static String getConfigureTypeName() {
    return Resources.getString("Editor.GamePieceImageDefinitions.component_type"); //$NON-NLS-1$
  }

  @Override
  public void add(Buildable b) {
    super.add(b);
    if (b instanceof GamePieceLayoutsContainer) {
      definitions = (GamePieceLayoutsContainer) b;
    }
    else if (b instanceof ColorManager) {
      colors = (ColorManager) b;
    }
    else if (b instanceof FontManager) {
      fonts = (FontManager) b;
    }
  }

  @Override
  public void remove(Buildable b) {
    super.remove(b);
    if (b instanceof GamePieceLayoutsContainer) {
      definitions = null;
    }
    else if (b instanceof ColorManager) {
      colors = null;
    }
    else if (b instanceof FontManager) {
      fonts = null;
    }
  }

  @Override
  public HelpFile getHelpFile() {
    return HelpFile.getReferenceManualPage("GamePieceImageDefinitions.html"); //$NON-NLS-1$
  }

  @Override
  public void removeFrom(Buildable parent) {
  }

  public GamePieceImage getGenericDefn(String defnName) {

    return definitions.getGenericDefn(defnName);

  }

  @Override
  public boolean isUnique() {
    return true;
  }

  @Override
  public boolean isMandatory() {
    return true;
  }
}

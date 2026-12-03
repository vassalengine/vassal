/*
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
package VASSAL.build.module.gamepieceimage;

import java.awt.Color;

import org.w3c.dom.Document;
import org.w3c.dom.Element;

import VASSAL.build.Buildable;

/**
 * Stands where a module's Game Piece Images would be in the buildFile, and
 * notes what the managers answer at the moment it is built -- which is the
 * moment a real image reads its colours and is drawn. A top-level class
 * because the Builder makes it from its name in an XML tag, and a tag cannot
 * hold the dollar sign of a nested one.
 */
public class BuildOrderProbe implements Buildable {
  /** What each probe saw, most recent last; cleared by the test. */
  static Color colourSeen;
  static String fontStyleSeen;

  @Override
  public void build(Element e) {
    colourSeen = new ColorSwatch(e.getAttribute("colour")).getColor();
    fontStyleSeen = FontManager.getFontManager()
                               .getFontStyle(e.getAttribute("style"))
                               .getConfigureName();
  }

  @Override
  public void addTo(Buildable parent) {
  }

  @Override
  public void add(Buildable child) {
  }

  @Override
  public Element getBuildElement(Document doc) {
    return doc.createElement(getClass().getName());
  }
}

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
import java.awt.image.BufferedImage;
import java.io.ByteArrayInputStream;
import java.io.StringReader;
import java.util.ArrayList;
import java.util.List;

import javax.imageio.ImageIO;
import javax.xml.parsers.DocumentBuilder;
import javax.xml.parsers.DocumentBuilderFactory;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.mockito.MockedStatic;
import org.w3c.dom.Document;
import org.w3c.dom.Element;
import org.w3c.dom.Node;
import org.xml.sax.InputSource;

import VASSAL.build.GameModule;
import VASSAL.tools.ArchiveWriter;
import VASSAL.tools.DataArchive;
import VASSAL.tools.ResourcePathFinder;

import static org.hamcrest.MatcherAssert.assertThat;
import static org.hamcrest.Matchers.contains;
import static org.hamcrest.Matchers.is;
import static org.hamcrest.Matchers.notNullValue;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * A Game Piece Image reads its colours as it is built and is drawn then too,
 * so the ColorManager and FontManager have to be built before the images
 * whatever order the buildFile has them in. A ColorManager which came after
 * the images was built too late to be asked, and every colour it defines was
 * drawn black.
 *
 * <p>See vassalengine/vassal#15403.</p>
 */
public class ImageManagersAreBuiltFirstTest {

  private static final String PKG = "VASSAL.build.module.gamepieceimage.";

  private static final String COLOURS =
    "<" + PKG + "ColorManager>" +
      "<" + PKG + "ColorSwatch name='MyBlue' color='0,0,255'/>" +
    "</" + PKG + "ColorManager>";

  private static final String FONTS =
    "<" + PKG + "FontManager>" +
      "<" + PKG + "FontStyle name='Mine' style='Dialog,0,12'/>" +
    "</" + PKG + "FontManager>";

  private static final String IMAGES =
    "<" + PKG + "BuildOrderProbe colour='MyBlue' style='Mine'/>";

  private static final String CONTAINER =
    "<" + PKG + "GamePieceLayoutsContainer/>";

  /** A real layout holding a real image whose background is a user colour. */
  private static final String REAL_IMAGE =
    "<" + PKG + "GamePieceLayoutsContainer>" +
      "<" + PKG + "GamePieceLayout name='Layout' width='20' height='20' border='None' layout=''>" +
        "<" + PKG + "GamePieceImage name='counter' props='' bgColor='MyBlue' borderColor='BLACK'/>" +
      "</" + PKG + "GamePieceLayout>" +
    "</" + PKG + "GamePieceLayoutsContainer>";

  /** The Editor's archive, when a test wants to see what was written to it. */
  private ArchiveWriter writer;

  private ColorManager savedColors;
  private FontManager savedFonts;
  private GamePieceImageDefinitions savedDefinitions;

  /** All three keep a static instance. Put back whatever was there. */
  @BeforeEach
  public void rememberInstances() {
    savedColors = ColorManager.instance;
    savedFonts = FontManager.instance;
    savedDefinitions = GamePieceImageDefinitions.instance;
    ColorManager.instance = null;
    FontManager.instance = null;
    BuildOrderProbe.colourSeen = null;
    BuildOrderProbe.fontStyleSeen = null;
  }

  @AfterEach
  public void restoreInstances() {
    ColorManager.instance = savedColors;
    FontManager.instance = savedFonts;
    GamePieceImageDefinitions.instance = savedDefinitions;
  }

  private static Document parse(String children) throws Exception {
    final DocumentBuilder db =
      DocumentBuilderFactory.newInstance().newDocumentBuilder();
    return db.parse(new InputSource(new StringReader(
      "<" + PKG + "GamePieceImageDefinitions>" + children +
      "</" + PKG + "GamePieceImageDefinitions>"
    )));
  }

  private GamePieceImageDefinitions build(String children) throws Exception {
    // Building a component with attributes asks the module whether it is
    // being translated, and the module's archive for each class it names.
    final GameModule mod = mock(GameModule.class);
    final DataArchive archive = mock(DataArchive.class);
    when(archive.loadClass(anyString()))
      .thenAnswer(inv -> Class.forName(inv.getArgument(0)));
    when(mod.getDataArchive()).thenReturn(archive);
    when(mod.getArchiveWriter()).thenReturn(writer);
    final ResourcePathFinder paths = mock(ResourcePathFinder.class);
    when(paths.findImagePath(anyString()))
      .thenAnswer(inv -> "images/" + inv.getArgument(0));
    when(mod.getResourcePathFinder()).thenReturn(paths);

    final GamePieceImageDefinitions defs = new GamePieceImageDefinitions();
    try (MockedStatic<GameModule> gm = mockStatic(GameModule.class)) {
      gm.when(GameModule::getGameModule).thenReturn(mod);
      defs.build(parse(children).getDocumentElement());
    }
    return defs;
  }

  /** The order the component would be written back to the buildFile in. */
  private static List<String> savedOrder(GamePieceImageDefinitions defs) throws Exception {
    final Document doc =
      DocumentBuilderFactory.newInstance().newDocumentBuilder().newDocument();
    final Element e = defs.getBuildElement(doc);

    final List<String> names = new ArrayList<>();
    for (Node n = e.getFirstChild(); n != null; n = n.getNextSibling()) {
      if (n.getNodeType() == Node.ELEMENT_NODE) {
        names.add(((Element) n).getTagName().substring(PKG.length()));
      }
    }
    return names;
  }

  @Test
  public void aColourDefinedAfterTheImagesIsKnownWhenTheyAreBuilt() throws Exception {
    build(CONTAINER + IMAGES + COLOURS + FONTS);
    assertThat(BuildOrderProbe.colourSeen, is(Color.BLUE));
  }

  @Test
  public void aFontStyleDefinedAfterTheImagesIsKnownWhenTheyAreBuilt() throws Exception {
    build(CONTAINER + IMAGES + COLOURS + FONTS);
    assertThat(BuildOrderProbe.fontStyleSeen, is("Mine"));
  }

  @Test
  public void lateManagersAreWrittenBackAheadOfTheImages() throws Exception {
    assertThat(
      savedOrder(build(CONTAINER + IMAGES + COLOURS + FONTS)),
      contains("ColorManager", "FontManager", "GamePieceLayoutsContainer", "BuildOrderProbe")
    );
  }

  @Test
  public void onlyTheLateManagerMoves() throws Exception {
    assertThat(
      savedOrder(build(FONTS + CONTAINER + IMAGES + COLOURS)),
      contains("FontManager", "ColorManager", "GamePieceLayoutsContainer", "BuildOrderProbe")
    );
    assertThat(BuildOrderProbe.colourSeen, is(Color.BLUE));
  }

  /**
   * The whole of it with nothing standing in: in the Editor a Game Piece Image
   * is drawn as it is built and the result goes into the module archive, so
   * this is the picture which would be saved.
   */
  @Test
  public void theImageWrittenToTheArchiveHasAColourDefinedAfterIt() throws Exception {
    writer = mock(ArchiveWriter.class);
    build(REAL_IMAGE + COLOURS + FONTS);

    final ArgumentCaptor<byte[]> png = ArgumentCaptor.forClass(byte[].class);
    verify(writer).addImage(eq("counter"), png.capture());

    final BufferedImage img = ImageIO.read(new ByteArrayInputStream(png.getValue()));
    assertThat(new Color(img.getRGB(10, 10)), is(Color.BLUE));
  }

  /** Control: the order every module which opened before has. */
  @Test
  public void managersWhichAreAlreadyFirstStayAsTheyAre() throws Exception {
    assertThat(
      savedOrder(build(FONTS + COLOURS + CONTAINER + IMAGES)),
      contains("FontManager", "ColorManager", "GamePieceLayoutsContainer", "BuildOrderProbe")
    );
    assertThat(BuildOrderProbe.colourSeen, is(Color.BLUE));
    assertThat(BuildOrderProbe.fontStyleSeen, is("Mine"));
  }

  /**
   * Control: with no managers in the buildFile there are no user colours to
   * miss. The images are built against the stand-in, and the managers are
   * created afterwards as before.
   */
  @Test
  public void aBuildFileWithNoManagersStillGetsThem() throws Exception {
    final GamePieceImageDefinitions defs = build(CONTAINER + IMAGES);
    assertThat(BuildOrderProbe.colourSeen, is(Color.BLACK));
    assertThat(defs.colors, is(notNullValue()));
    assertThat(defs.fonts, is(notNullValue()));
    assertThat(
      savedOrder(defs),
      contains("GamePieceLayoutsContainer", "BuildOrderProbe", "ColorManager", "FontManager")
    );
  }

  @Test
  public void aNewComponentIsBuiltAsBefore() {
    final GamePieceImageDefinitions defs = new GamePieceImageDefinitions();
    defs.build(null);
    assertThat(defs.colors, is(notNullValue()));
    assertThat(defs.fonts, is(notNullValue()));
    assertThat(defs.definitions, is(notNullValue()));
  }
}

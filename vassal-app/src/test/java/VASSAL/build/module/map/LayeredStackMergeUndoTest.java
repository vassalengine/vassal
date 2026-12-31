package VASSAL.build.module.map;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;

import VASSAL.counters.BasicPiece;
import VASSAL.counters.GamePiece;
import VASSAL.counters.Stack;

import java.util.Arrays;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;

/**
 * Runs the {@link StackMergeUndoTest} cases on a map with Game Piece Layers, with the
 * pieces in a layer below the top one, and checks afterwards that nothing would be
 * saved without a map.
 */
public class LayeredStackMergeUndoTest extends StackMergeUndoTest {

  private static final String LAYER_PROPERTY = "Layer"; // NON-NLS
  private static final String UNITS = "units"; // NON-NLS

  @BeforeEach
  public void addLayers() {
    final LayeredPieceCollection layers = new LayeredPieceCollection();
    layers.setAttribute(LayeredPieceCollection.PROPERTY_NAME, LAYER_PROPERTY);
    layers.setAttribute(LayeredPieceCollection.LAYER_ORDER, "bottom," + UNITS + ",sky"); // NON-NLS
    layers.addTo(map);
  }

  @Override
  protected BasicPiece createPiece() {
    return new BasicPiece() {
      @Override
      public Object getProperty(Object key) {
        return LAYER_PROPERTY.equals(key) ? UNITS : super.getProperty(key);
      }
    };
  }

  @AfterEach
  public void nothingIsLeftWithoutAMap() {
    final java.util.List<GamePiece> onMap = Arrays.asList(map.getAllPieces());
    for (final GamePiece p : onMap) {
      assertSame(map, p.getMap(), "Stack " + p.getId() + " is on the map but has no map"); // NON-NLS
    }
    for (final GamePiece p : pieces.values()) {
      if (p instanceof Stack) {
        final Stack s = (Stack) p;
        if (!s.isEmpty() && s.getMap() == null) {
          assertFalse(s.getState().startsWith("null"), "Stack " + s.getId() + " would be saved with no map"); // NON-NLS
        }
      }
      else if (p.getMap() != null) {
        final GamePiece drawn = p.getParent() == null ? p : p.getParent();
        assertSame(map, drawn.getMap(), "piece " + p.getId() + " is in a Stack with no map"); // NON-NLS
        assertTrue(onMap.contains(drawn), "piece " + p.getId() + " is not drawn on the map"); // NON-NLS
      }
    }
  }
}

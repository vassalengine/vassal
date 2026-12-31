package VASSAL.build.module.map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import VASSAL.build.GameModule;
import VASSAL.build.module.GameState;
import VASSAL.build.module.GlobalOptions;
import VASSAL.build.module.Map;
import VASSAL.build.module.index.IndexManager;
import VASSAL.command.Command;
import VASSAL.command.RemovePiece;
import VASSAL.counters.BasicPiece;
import VASSAL.counters.GamePiece;
import VASSAL.counters.Properties;
import VASSAL.counters.Stack;
import VASSAL.preferences.Prefs;

import java.awt.Point;
import java.util.Arrays;
import java.util.HashMap;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.MockedStatic;
import org.mockito.Mockito;

/**
 * Removing a Stack from a map with Game Piece Layers must take it off the map,
 * even though its pieces are put back on the map first.
 */
public class LayeredStackRemoveTest {

  private static final String LAYER_PROPERTY = "MapLayer"; // NON-NLS
  private static final String LAND = "Land"; // NON-NLS

  private static class TestMap extends Map {
    void register() {
      idMgr.add(this);
    }

    void unregister() {
      idMgr.remove(this);
    }
  }

  private static class LayeredPiece extends BasicPiece {
    @Override
    public Object getProperty(Object key) {
      return LAYER_PROPERTY.equals(key) ? LAND : super.getProperty(key);
    }
  }

  private static class HiddenPiece extends LayeredPiece {
    @Override
    public Object getProperty(Object key) {
      return Properties.INVISIBLE_TO_ME.equals(key) ? Boolean.TRUE : super.getProperty(key);
    }
  }

  private MockedStatic<GameModule> staticGm;
  private MockedStatic<GlobalOptions> staticGo;
  private TestMap map;
  private final java.util.Map<String, GamePiece> pieces = new HashMap<>();
  private int nextId = 0;

  @BeforeEach
  public void setUp() {
    staticGo = Mockito.mockStatic(GlobalOptions.class);
    staticGo.when(GlobalOptions::getInstance).thenReturn(mock(GlobalOptions.class));

    final GameState gs = mock(GameState.class);
    when(gs.getPieceForId(any())).thenAnswer(i -> i.getArgument(0) == null ? null : pieces.get((String) i.getArgument(0)));
    doAnswer(i -> {
      final GamePiece p = i.getArgument(0);
      if (p.getId() == null) {
        p.setId("new" + nextId++); // NON-NLS
      }
      pieces.put(p.getId(), p);
      return null;
    }).when(gs).addPiece(any(GamePiece.class));
    doAnswer(i -> {
      pieces.remove(((GamePiece) i.getArgument(0)).getId());
      return null;
    }).when(gs).removePiece(any(GamePiece.class));
    doAnswer(i -> {
      pieces.remove((String) i.getArgument(0));
      return null;
    }).when(gs).removePiece(anyString());

    final GameModule gm = mock(GameModule.class);
    when(gm.getGameState()).thenReturn(gs);
    when(gm.getIndexManager()).thenReturn(mock(IndexManager.class));
    final Prefs prefs = mock(Prefs.class);
    when(prefs.getValue(anyString())).thenReturn(1);
    when(gm.getPrefs()).thenReturn(prefs);
    staticGm = Mockito.mockStatic(GameModule.class);
    staticGm.when(GameModule::getGameModule).thenReturn(gm);

    map = new TestMap();
    map.register();
    new StackMetrics().addTo(map);
    final LayeredPieceCollection layers = new LayeredPieceCollection();
    layers.setAttribute(LayeredPieceCollection.PROPERTY_NAME, LAYER_PROPERTY);
    layers.setAttribute(LayeredPieceCollection.LAYER_ORDER, LAND + ",Top"); // NON-NLS
    layers.addTo(map);
  }

  @AfterEach
  public void tearDown() {
    map.unregister();
    staticGm.close();
    staticGo.close();
  }

  private LayeredPiece newPiece(String id, Point pos) {
    final LayeredPiece p = new LayeredPiece();
    p.setId(id);
    p.setPosition(pos);
    pieces.put(id, p);
    return p;
  }

  private Stack newStack(String id, Point pos, GamePiece... contents) {
    final Stack s = new Stack();
    s.setId(id);
    pieces.put(id, s);
    s.setPosition(pos);
    for (final GamePiece p : contents) {
      s.add(p);
    }
    map.addPiece(s);
    return s;
  }

  private void assertNoMaplessPiecesOnMap() {
    for (final GamePiece p : map.getAllPieces()) {
      assertSame(map, p.getMap(), "piece " + p.getId() + " is in the map's list but has no map"); // NON-NLS
    }
  }

  @Test
  public void removingStackTakesItOffLayeredMap() {
    final Point pos = new Point(100, 200);
    final LayeredPiece piece = newPiece("piece", pos); // NON-NLS
    final Stack stack = newStack("stack", pos, piece); // NON-NLS

    new RemovePiece(stack).execute();

    assertFalse(Arrays.asList(map.getAllPieces()).contains(stack), "removed Stack is still on the map");
    assertSame(map, piece.getMap());
    assertNoMaplessPiecesOnMap();
  }

  @Test
  public void removingEmptiedStackTakesItOffLayeredMap() {
    // Undoing back through a replayed log can remove a Stack whose pieces have already left it
    final Point pos = new Point(100, 200);
    final LayeredPiece piece = newPiece("piece", pos); // NON-NLS
    final Stack stack = newStack("stack", pos, piece); // NON-NLS
    stack.remove(piece);
    map.addPiece(piece);

    new RemovePiece(stack).execute();

    assertFalse(Arrays.asList(map.getAllPieces()).contains(stack), "removed empty Stack is still on the map");
    assertNoMaplessPiecesOnMap();
  }

  @Test
  public void emptiedStackKeepsItsLayer() {
    final Point pos = new Point(100, 200);
    final LayeredPiece piece = newPiece("piece", pos); // NON-NLS
    // A Stack on a map binds to the layer of its first piece, as one loaded from a save does
    final Stack stack = newStack("stack", pos); // NON-NLS
    stack.add(piece);
    final CompoundPieceCollection layers = (CompoundPieceCollection) map.getPieceCollection();
    final int layer = layers.getLayerForPiece(piece);
    assertEquals(layer, stack.getLayer());
    stack.remove(piece);
    map.addPiece(piece);

    assertEquals(layer, layers.getLayerForPiece(stack), "emptied Stack moved to another layer");

    // Putting it back after its removal is undone must not list it twice
    final Command remove = new RemovePiece(stack);
    remove.execute();
    remove.getUndoCommand().execute();
    map.addPiece(stack);
    assertEquals(1, Arrays.stream(map.getAllPieces()).filter(p -> p == stack).count(), "Stack is listed more than once");
    assertTrue(map.indexOf(stack) >= 0);
  }

  @Test
  public void undoMoveToEmptyHexLeavesNoMaplessStack() {
    final Point originPos = new Point(100, 200);
    final LayeredPiece moving = newPiece("moving", originPos); // NON-NLS
    newStack("origin", originPos, moving); // NON-NLS

    final Command move = map.placeOrMerge(moving, new Point(200, 200));
    move.getUndoCommand().execute();
    assertNoMaplessPiecesOnMap();

    // Moving there again must put the piece in a Stack that is on the map
    map.placeOrMerge(moving, new Point(200, 200));
    assertSame(map, moving.getMap());
    final Stack parent = moving.getParent();
    assertSame(map, parent.getMap(), "piece was put in a Stack with no map");
    assertTrue(Arrays.asList(map.getAllPieces()).contains(parent));
    assertEquals(new Point(200, 200), moving.getPosition());
    assertNoMaplessPiecesOnMap();
  }

  @Test
  public void moveIgnoresEmptyStackThatHasLostItsMap() {
    final Point originPos = new Point(100, 200);
    final LayeredPiece moving = newPiece("moving", originPos); // NON-NLS
    final Stack origin = newStack("origin", originPos, moving); // NON-NLS

    // An empty Stack still in the map's collection but with no map of its own
    final Point destPos = new Point(200, 200);
    final Stack broken = new Stack();
    broken.setId("0"); // NON-NLS
    pieces.put(broken.getId(), broken);
    broken.setPosition(destPos);
    map.addPiece(broken);
    final LayeredPiece other = newPiece("other", destPos); // NON-NLS
    broken.add(other); // binds the Stack to the pieces' layer
    broken.remove(other);
    broken.setMap(null);

    // A move out of the origin Stack into the broken Stack's position
    new VASSAL.command.MovePiece(moving.getId(), map.getIdentifier(), destPos, null,
      map.getIdentifier(), originPos, null, null).execute();

    assertTrue(broken.isEmpty(), "piece was put in a Stack with no map");
    assertSame(map, moving.getMap());
    assertTrue(origin.isEmpty());
  }

  /** Moves each piece to the point, merging them into one Stack, as dragging a Stack does */
  private Command moveAll(Point to, GamePiece... moving) {
    Command c = null;
    for (final GamePiece p : moving) {
      final Command m = map.placeOrMerge(p, to);
      c = c == null ? m : c.append(m);
    }
    return c;
  }

  /** Every non-empty Stack in the map's list would be saved with this map, so reloads in place */
  private void assertSavedOnMap() {
    for (final GamePiece p : map.getAllPieces()) {
      if (p instanceof Stack && !((Stack) p).isEmpty()) {
        final String state = p.getState();
        assertFalse(state.startsWith("null;"), "Stack " + p.getId() + " would be saved with no map: " + state); // NON-NLS
      }
    }
  }

  @Test
  public void stepBackThroughReplayedMoveAndStepAgain() {
    // A replaying player undoes a replayed move to an empty point, then steps forward over it again
    final Point origin = new Point(100, 200);
    final LayeredPiece a = newPiece("a", origin); // NON-NLS
    final LayeredPiece b = newPiece("b", origin); // NON-NLS
    newStack("origin", origin, a, b); // NON-NLS

    final Command replayed = moveAll(new Point(200, 200), a, b);
    replayed.getUndoCommand().execute();
    replayed.execute();

    assertSame(map, a.getMap());
    assertSame(map, b.getMap());
    assertNoMaplessPiecesOnMap();
    assertSavedOnMap();
  }

  @Test
  public void moveUndoMoveOnUndoKeepsStackForSave() {
    // Move a Stack, Undo, move it to the same point and on, Undo, then save
    final Point origin = new Point(100, 200);
    final Point first = new Point(200, 200);
    final LayeredPiece a = newPiece("a", origin); // NON-NLS
    final LayeredPiece b = newPiece("b", origin); // NON-NLS
    newStack("origin", origin, a, b); // NON-NLS

    moveAll(first, a, b).getUndoCommand().execute();
    moveAll(first, a, b);
    moveAll(new Point(300, 200), a, b).getUndoCommand().execute();

    assertEquals(first, a.getPosition());
    assertSame(map, a.getMap());
    assertSame(map, b.getMap());
    assertNoMaplessPiecesOnMap();
    assertSavedOnMap();
  }

  @Test
  public void moveUndoMoveOnUndoWithHiddenPieces() {
    // The same, with pieces this player can't see, whose Stack finds its layer another way
    final Point origin = new Point(100, 200);
    final Point first = new Point(200, 200);
    final HiddenPiece a = new HiddenPiece();
    a.setId("a"); // NON-NLS
    a.setPosition(origin);
    pieces.put("a", a); // NON-NLS
    final HiddenPiece b = new HiddenPiece();
    b.setId("b"); // NON-NLS
    b.setPosition(origin);
    pieces.put("b", b); // NON-NLS
    newStack("origin", origin, a, b); // NON-NLS

    moveAll(first, a, b).getUndoCommand().execute();
    moveAll(first, a, b);
    moveAll(new Point(300, 200), a, b).getUndoCommand().execute();

    assertSame(map, a.getMap());
    assertSame(map, b.getMap());
    assertNoMaplessPiecesOnMap();
    assertSavedOnMap();
  }
}

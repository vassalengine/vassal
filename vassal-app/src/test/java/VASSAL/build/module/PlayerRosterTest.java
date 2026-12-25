package VASSAL.build.module;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import VASSAL.build.GameModule;
import VASSAL.command.ChangePiece;
import VASSAL.command.Command;
import VASSAL.configure.StringEnumConfigurer;
import VASSAL.configure.password.ToggleablePasswordConfigurer;
import VASSAL.preferences.Prefs;

import java.util.List;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.MockedStatic;
import org.mockito.Mockito;

/**
 * A player joining a game or changing sides can't be undone, so UnDo has to stop there.
 */
public class PlayerRosterTest {

  /** A roster where the player always changes to the same side */
  private static class BlueRoster extends PlayerRoster {
    @Override
    protected String promptForSide() {
      return "Blue";
    }
  }

  private MockedStatic<GameModule> staticGm;
  private MockedStatic<GlobalOptions> staticGo;
  private GameModule gm;
  private BasicLogger logger;
  private PlayerRoster roster;

  @BeforeEach
  public void setUp() {
    staticGm = Mockito.mockStatic(GameModule.class);
    gm = mock(GameModule.class);
    staticGm.when(GameModule::getGameModule).thenReturn(gm);
    staticGm.when(GameModule::getActiveUserId).thenReturn("me");

    staticGo = Mockito.mockStatic(GlobalOptions.class);
    final GlobalOptions go = mock(GlobalOptions.class);
    staticGo.when(GlobalOptions::getInstance).thenReturn(go);

    logger = new BasicLogger();
    when(gm.getLogger()).thenReturn(logger);
    when(gm.getBasicLogger()).thenReturn(logger);
    doAnswer(inv -> {
      logger.log(inv.getArgument(0));
      return null;
    }).when(gm).sendAndLog(any(Command.class));

    when(gm.getGameState()).thenReturn(new GameState());
    when(gm.getChatter()).thenReturn(mock(Chatter.class));
    when(gm.getPrefs()).thenReturn(mock(Prefs.class));
    when(gm.getServer()).thenReturn(mock(ServerConnection.class));

    roster = new BlueRoster();
    when(gm.getPlayerRoster()).thenReturn(roster);
  }

  @AfterEach
  public void tearDown() {
    staticGo.close();
    staticGm.close();
  }

  @ParameterizedTest
  @ValueSource(booleans = {false, true})
  public void sideChangeBlocksUndo(boolean hasStartupCommand) {
    final StartupGlobalKeyCommand sgkc = mock(StartupGlobalKeyCommand.class);
    when(sgkc.applyPlayerChange()).thenReturn(hasStartupCommand);
    when(gm.getBuildables()).thenReturn(List.of(sgkc));

    roster.add("me", "Me", "Red");
    roster.addSideChangeListenerToInstance(
      (oldSide, newSide) -> gm.sendAndLog(new ChangePiece("a", "1", "2"))
    );

    logger.log(new ChangePiece("b", "1", "2"));
    assertTrue(logger.undoAction.isEnabled());

    roster.launch();
    assertEquals("Blue", PlayerRoster.getMySide());
    assertFalse(logger.undoAction.isEnabled());

    // The next move can be undone, but nothing before it
    logger.log(new ChangePiece("c", "1", "2"));
    assertTrue(logger.undoAction.isEnabled());
    logger.undo();
    assertFalse(logger.undoAction.isEnabled());
  }

  @Test
  public void lastStepCanBeRepeatedAfterSideChange() {
    roster.add("me", "Me", "Red");
    logger.logInput.add(new ChangePiece("a", "1", "2"));

    roster.launch();
    logger.step();
    assertFalse(logger.stepAction.isEnabled());

    logger.undo();
    assertTrue(logger.isReplaying());
    assertTrue(logger.stepAction.isEnabled());
  }

  @Test
  public void nothingToUndoAfterJoiningOnline() {
    when(gm.getPasswordConfigurer()).thenReturn(mock(ToggleablePasswordConfigurer.class));
    when(gm.isMultiplayerConnected()).thenReturn(true);
    roster.sideConfig = new StringEnumConfigurer(null, "", new String[] {"Blue"});
    roster.sideConfig.setValue("Blue");

    // The setup wizard finishes before the game components are set up
    roster.finish();
    logger.setup(true);

    assertEquals("Blue", PlayerRoster.getMySide());
    assertFalse(logger.undoAction.isEnabled());
  }
}

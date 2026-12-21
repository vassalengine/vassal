/*
 *
 * Copyright (c) 2026 by vassalengine.org
 *
 * This library is free software; you can redistribute it and/or
 * modify it under the terms of the GNU Library General Public
 * License (LGPL) as published by the Free Software Foundation.
 *
 * This library is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the GNU
 * Library General Public License for more details.
 *
 * You should have received a copy of the GNU Library General Public
 * License along with this library; if not, copies are available
 * at http://www.opensource.org.
 */
package VASSAL.build.module;

import VASSAL.build.Buildable;
import VASSAL.build.GameModule;
import VASSAL.command.NullCommand;
import org.junit.jupiter.api.Test;
import org.mockito.MockedStatic;
import org.mockito.Mockito;
import java.util.ArrayList;
import java.util.List;

import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.*;

public class StartupGlobalKeyCommandTest {

  /**
   * Helper function to build a list of StartupGlobalKeyCommands.
   */
  private List<Buildable> buildStartupGKCList(List<String> strings) {
    final List<Buildable> list = new ArrayList<>();

    for (final String gkc : strings) {
      final StartupGlobalKeyCommand command = new StartupGlobalKeyCommand();
      command.setAttribute(StartupGlobalKeyCommand.WHEN_TO_APPLY, gkc);
      list.add(command);
    }
    return list;
  }

  @Test
  public void startupGKCApplyOnceOnNewGame() {
    try (MockedStatic<GameModule> staticGm = Mockito.mockStatic(GameModule.class)) {
      final GameModule gm = mock(GameModule.class);
      staticGm.when(GameModule::getGameModule).thenReturn(gm);
      final GameState gameState = new GameState();

      final List<Buildable> list = buildStartupGKCList(List.of(
              StartupGlobalKeyCommand.APPLY_FIRST_LAUNCH_OF_SESSION,
              StartupGlobalKeyCommand.APPLY_EVERY_LAUNCH_OF_SESSION,
              StartupGlobalKeyCommand.APPLY_START_OF_GAME_ONLY,
              StartupGlobalKeyCommand.APPLY_START_GAME_OR_SIDE_CHANGE
      ));
      when(gm.getBuildables()).thenReturn(list);

      gameState.doStartupGlobalKeyCommands(false);
      // Startup GKCs do not have key commands and therefore generate null commands.
      // Testing specifically for null command to filter out the FinishedStartupGlobalKeyCommands.
      Mockito.verify(gm, times(list.size())).sendAndLog(argThat((c) -> c instanceof NullCommand));

      // Repeat. Only APPLY_EVERY_LAUNCH_OF_SESSION fires.
      reset(gm);
      when(gm.getBuildables()).thenReturn(list);
      gameState.doStartupGlobalKeyCommands(false);
      Mockito.verify(gm, times(1)).sendAndLog(argThat((c) -> c instanceof NullCommand));

      // Remove APPLY_EVERY_LAUNCH_OF_SESSION and repeat expecting no startup GKCs.
      list.remove(1);

      reset(gm);
      when(gm.getBuildables()).thenReturn(list);
      gameState.doStartupGlobalKeyCommands(false);
      Mockito.verify(gm, never()).sendAndLog(any());
    }
  }

  /**
   * There is no APPLY_SIDE_CHANGE startup GKC when there are no sides defined.
   */
  @Test
  public void noSideChangeWhenNoSides() {
    try (MockedStatic<GameModule> staticGm = Mockito.mockStatic(GameModule.class)) {
      final GameModule gm = mock(GameModule.class);
      staticGm.when(GameModule::getGameModule).thenReturn(gm);
      final GameState gameState = new GameState();

      final List<Buildable> list = buildStartupGKCList(List.of(StartupGlobalKeyCommand.APPLY_SIDE_CHANGE));
      when(gm.getBuildables()).thenReturn(list);

      gameState.doStartupGlobalKeyCommands(false);
      Mockito.verify(gm, never()).sendAndLog(any());
    }
  }

  @Test
  public void noSideChangeWhenObserverJoins() {
    try (MockedStatic<GameModule> staticGm = Mockito.mockStatic(GameModule.class)) {
      final GameModule gm = mock(GameModule.class);
      staticGm.when(GameModule::getGameModule).thenReturn(gm);
      final GameState gameState = new GameState();

      final PlayerRoster roster = new PlayerRoster();
      roster.setAttribute(PlayerRoster.SIDES, new String[] {"Red"});
      when(gm.getPlayerRoster()).thenReturn(roster);
      staticGm.when(GameModule::getActiveUserId).thenReturn("observer");

      final List<Buildable> list = buildStartupGKCList(List.of(StartupGlobalKeyCommand.APPLY_SIDE_CHANGE));
      when(gm.getBuildables()).thenReturn(list);

      gameState.doStartupGlobalKeyCommands(false);
      Mockito.verify(gm, never()).sendAndLog(any());
    }
  }

  @Test
  public void applySideChangeWhenPlayersJoin() {
    try (MockedStatic<GameModule> staticGm = Mockito.mockStatic(GameModule.class)) {
      final GameModule gm = mock(GameModule.class);
      staticGm.when(GameModule::getGameModule).thenReturn(gm);
      final GameState gameState = new GameState();

      final PlayerRoster roster = new PlayerRoster();
      roster.add("id1", "", "Red");
      roster.add("id2", "", "Blue");
      when(gm.getPlayerRoster()).thenReturn(roster);
      staticGm.when(GameModule::getActiveUserId).thenReturn("id2");

      final List<Buildable> list = buildStartupGKCList(List.of(StartupGlobalKeyCommand.APPLY_SIDE_CHANGE));
      when(gm.getBuildables()).thenReturn(list);

      gameState.doStartupGlobalKeyCommands(false);
      Mockito.verify(gm, times(list.size())).sendAndLog(argThat((c) -> c instanceof NullCommand));
    }
  }

  @Test
  public void applySideChangeWhenRefereeJoins() {
    try (MockedStatic<GameModule> staticGm = Mockito.mockStatic(GameModule.class)) {
      final GameModule gm = mock(GameModule.class);
      staticGm.when(GameModule::getGameModule).thenReturn(gm);
      final GameState gameState = new GameState();

      final PlayerRoster roster = new PlayerRoster();
      roster.setAttribute(PlayerRoster.SIDES, new String[] {"Red"});
      roster.add("ref", "", PlayerRoster.REFEREE);
      when(gm.getPlayerRoster()).thenReturn(roster);
      staticGm.when(GameModule::getActiveUserId).thenReturn("ref");

      final List<Buildable> list = buildStartupGKCList(List.of(StartupGlobalKeyCommand.APPLY_SIDE_CHANGE));
      when(gm.getBuildables()).thenReturn(list);

      gameState.doStartupGlobalKeyCommands(false);
      Mockito.verify(gm, times(list.size())).sendAndLog(argThat((c) -> c instanceof NullCommand));
    }
  }

  @Test
  public void applySideChangeWhenPlayerSwitchesSide() {
    try (MockedStatic<GameModule> staticGm = Mockito.mockStatic(GameModule.class)) {
      final GameModule gm = mock(GameModule.class);
      staticGm.when(GameModule::getGameModule).thenReturn(gm);
      final GameState gameState = new GameState();

      final PlayerRoster roster = new PlayerRoster();
      roster.setAttribute(PlayerRoster.SIDES, new String[] {"Red"}); // unclaimed side
      roster.add("playerId", "", "Green");
      when(gm.getPlayerRoster()).thenReturn(roster);
      staticGm.when(GameModule::getActiveUserId).thenReturn("playerId");

      final List<Buildable> list = buildStartupGKCList(List.of(StartupGlobalKeyCommand.APPLY_SIDE_CHANGE));
      when(gm.getBuildables()).thenReturn(list);

      gameState.doStartupGlobalKeyCommands(true);
      Mockito.verify(gm, times(list.size())).sendAndLog(argThat((c) -> c instanceof NullCommand));
    }
  }

  @Test
  public void noSideChangeWhenPlayerRetiresToObserver() {
    try (MockedStatic<GameModule> staticGm = Mockito.mockStatic(GameModule.class)) {
      final GameModule gm = mock(GameModule.class);
      staticGm.when(GameModule::getGameModule).thenReturn(gm);
      final GameState gameState = new GameState();

      final PlayerRoster roster = new PlayerRoster();
      roster.setAttribute(PlayerRoster.SIDES, new String[] {"Red"});
      roster.add("playerId", "", PlayerRoster.OBSERVER);
      when(gm.getPlayerRoster()).thenReturn(roster);
      staticGm.when(GameModule::getActiveUserId).thenReturn("playerId");

      final List<Buildable> list = buildStartupGKCList(List.of(StartupGlobalKeyCommand.APPLY_SIDE_CHANGE));
      when(gm.getBuildables()).thenReturn(list);

      gameState.doStartupGlobalKeyCommands(true);
      Mockito.verify(gm, never()).sendAndLog(any());
    }
  }
}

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
package VASSAL.build;

import java.util.ArrayList;
import java.util.List;
import java.util.NoSuchElementException;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.MockedStatic;

import VASSAL.build.module.BasicCommandEncoder;
import VASSAL.build.module.PlayerRoster;
import VASSAL.command.ChangePiece;
import VASSAL.command.Command;
import VASSAL.command.CommandEncoder;
import VASSAL.command.NullCommand;
import VASSAL.tools.ErrorDialog;

import static org.hamcrest.MatcherAssert.assertThat;
import static org.hamcrest.Matchers.containsString;
import static org.hamcrest.Matchers.empty;
import static org.hamcrest.Matchers.hasSize;
import static org.hamcrest.Matchers.instanceOf;
import static org.hamcrest.Matchers.is;
import static org.hamcrest.Matchers.not;
import static org.hamcrest.Matchers.nullValue;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

/**
 * A command with fewer fields than its format has used to stop a saved game or
 * a log loading at all, with NoSuchElementException from the encoder which
 * was reading it. It is bad data in the file, and one such command should not
 * cost the rest of the game.
 *
 * <p>The two commands used here are the ones VASSAL wrote, before 3.8.3, for a
 * value ending in a backslash: the backslash escaped the delimiter after it
 * and the next field was swallowed. That is how the Twixt module's
 * "Red Link 11-5 \" piece came to be unreadable (vassalengine/vassal#12329,
 * #12354), and it is the likeliest reading of #14958.</p>
 */
public class IncompleteCommandTest {

  /** An Add Piece command for a piece whose type ends with a backslash. */
  private static final String SHORT_ADD_PIECE =
    "+/1685149871/piece;;;link.png;Red Link 11-5 \\/null;120;240;7";

  /** A PlayerRoster entry for a player whose name ends with a backslash. */
  private static final String SHORT_PLAYER =
    "PLAYER\tpassword-in-the-clear\tNiek\\\tAllied";

  private MockedStatic<ErrorDialog> errorDialog;
  private List<BadDataReport> reports;

  @BeforeEach
  public void collectReports() {
    reports = new ArrayList<>();
    errorDialog = mockStatic(ErrorDialog.class);
    errorDialog.when(() -> ErrorDialog.dataWarning(any(BadDataReport.class)))
               .thenAnswer(inv -> reports.add(inv.getArgument(0)));
  }

  @AfterEach
  public void stopCollecting() {
    errorDialog.close();
  }

  /** The real PlayerRoster decode and encode, without building a roster. */
  private static PlayerRoster roster() {
    final PlayerRoster r = mock(PlayerRoster.class);
    when(r.decode(anyString())).thenCallRealMethod();
    when(r.encode(any(Command.class))).thenCallRealMethod();
    return r;
  }

  private static Command decode(String command, CommandEncoder... encoders) {
    return GameModule.decodeSubCommand(encoders, command);
  }

  /**
   * The two commands fail in the encoders exactly as the reports show: the
   * same exception, from the same two frames.
   */
  @Test
  public void theseAreTheCommandsTheReportsShow() {
    final NoSuchElementException piece = assertThrows(
      NoSuchElementException.class,
      () -> new BasicCommandEncoder().decode(SHORT_ADD_PIECE)
    );
    assertThat(piece.getStackTrace()[0].toString(), containsString("SequenceEncoder$Decoder.nextToken"));
    assertThat(piece.getStackTrace()[1].toString(), containsString("BasicCommandEncoder.decode"));

    final NoSuchElementException player = assertThrows(
      NoSuchElementException.class,
      () -> roster().decode(SHORT_PLAYER)
    );
    assertThat(player.getStackTrace()[0].toString(), containsString("SequenceEncoder$Decoder.nextToken"));
    assertThat(player.getStackTrace()[1].toString(), containsString("PlayerRoster.decode"));
  }

  @Test
  public void anAddPieceCommandShortOfItsStateIsSkippedBug12329() {
    final Command c = decode(SHORT_ADD_PIECE, new BasicCommandEncoder());
    assertThat(c, is(instanceOf(NullCommand.class)));
    assertThat(reports, hasSize(1));
  }

  @Test
  public void aPlayerEntryShortOfItsSideIsSkippedBug14958() {
    final Command c = decode(SHORT_PLAYER, roster());
    assertThat(c, is(instanceOf(NullCommand.class)));
    assertThat(reports, hasSize(1));
  }

  /**
   * The report goes to the chat window and the error log, and a PlayerRoster
   * entry holds the player's password.
   */
  @Test
  public void theReportSaysWhichKindOfCommandAndNothingOfWhatIsInIt() {
    decode(SHORT_PLAYER, roster());

    final String data = reports.get(0).getData();
    assertThat(data, containsString("PLAYER"));
    assertThat(data, not(containsString("password-in-the-clear")));
    assertThat(data, not(containsString("Niek")));
  }

  @Test
  public void aCommandWhichStartsWithASymbolIsNamedByIt() {
    assertThat(GameModule.describeCommand(SHORT_ADD_PIECE), is("+ (" + SHORT_ADD_PIECE.length() + ")"));
    assertThat(GameModule.describeCommand(""), is(" (0)"));
  }

  /** No encoder after the one which recognized the command is asked. */
  @Test
  public void theEncodersAfterTheOneWhichFailedAreNotTried() {
    final CommandEncoder later = mock(CommandEncoder.class);
    final Command c = decode(SHORT_PLAYER, roster(), later);

    assertThat(c, is(instanceOf(NullCommand.class)));
    verifyNoInteractions(later);
  }

  /** Control: a complete command is decoded exactly as before. */
  @Test
  public void aCompleteCommandIsDecodedAndNothingIsReported() {
    final Command c = decode("D/1685149871/new state/old state", new BasicCommandEncoder());
    assertThat(c, is(instanceOf(ChangePiece.class)));
    assertThat(reports, is(empty()));
  }

  /** Control: a command no encoder knows is still answered with null. */
  @Test
  public void aCommandNoEncoderRecognizesIsStillNull() {
    final CommandEncoder none = mock(CommandEncoder.class);
    assertThat(decode("WHATEVER\t1", none, none), is(nullValue()));
    assertThat(reports, is(empty()));
  }

  /** Control: nothing else an encoder throws is taken for bad data. */
  @Test
  public void anyOtherExceptionStillEscapes() {
    final CommandEncoder broken = mock(CommandEncoder.class);
    when(broken.decode(anyString())).thenThrow(new IllegalStateException("a bug"));

    assertThrows(IllegalStateException.class, () -> decode("X", broken));
    assertThat(reports, is(empty()));
  }

  /**
   * Control, and the other half of the story: since 3.8.3 a value ending with
   * a backslash is written so that it reads back whole, so new files do not
   * hold such a command in the first place.
   */
  @Test
  public void aNameEndingWithABackslashIsNowWrittenSoThatItReadsBack() {
    final PlayerRoster r = roster();
    final String written =
      r.encode(new PlayerRoster.Add(r, "password", "Niek\\", "Allied"));

    final Command c = decode(written, r);
    assertThat(c, is(instanceOf(PlayerRoster.Add.class)));
    assertThat(r.encode(c), is(written));
    assertThat(reports, is(empty()));
  }
}

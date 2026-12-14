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
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
 * Library General Public License for more details.
 *
 * You should have received a copy of the GNU Library General Public
 * License along with this library; if not, copies are available
 * at http://www.opensource.org.
 */
package VASSAL.build.module.properties;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import org.junit.jupiter.api.Test;

public class IncrementPropertyTest {

  private static String increment(String oldValue, String incr, int min, int max, boolean wrap) {
    final IncrementProperty.Constraints constraints = mock(IncrementProperty.Constraints.class);
    when(constraints.isNumeric()).thenReturn(true);
    when(constraints.isWrap()).thenReturn(wrap);
    when(constraints.getMinimumValue()).thenReturn(min);
    when(constraints.getMaximumValue()).thenReturn(max);
    return new IncrementProperty(mock(PropertyChangerConfigurer.class), incr, constraints).getNewValue(oldValue);
  }

  @Test
  public void wrapsAboveMaximum() {
    assertEquals("1", increment("5", "1", 1, 5, true));
    assertEquals("2", increment("4", "3", 1, 5, true));
  }

  @Test
  public void wrapsBelowMinimum() {
    assertEquals("5", increment("1", "-1", 1, 5, true));
    assertEquals("4", increment("2", "-3", 1, 5, true));
  }

  @Test
  public void clampsWithoutWrap() {
    assertEquals("5", increment("4", "3", 1, 5, false));
    assertEquals("1", increment("2", "-3", 1, 5, false));
  }

  @Test
  public void wrapWithMaximumOneBelowMinimumDoesNotDivideByZero() {
    // Same result as without wrap: the value is held at the minimum
    assertEquals("1", increment("3", "1", 1, 0, true));
    assertEquals(increment("3", "1", 1, 0, false), increment("3", "1", 1, 0, true));
  }

  @Test
  public void wrapWithMaximumBelowMinimumActsLikeNoWrap() {
    assertEquals(increment("3", "1", 5, 2, false), increment("3", "1", 5, 2, true));
    assertEquals(increment("3", "-1", 5, 2, false), increment("3", "-1", 5, 2, true));
  }
}

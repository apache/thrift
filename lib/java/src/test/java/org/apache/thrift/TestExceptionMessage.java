package org.apache.thrift;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;

import org.junit.jupiter.api.Test;
import thrift.test.ExceptionWithoutFields;
import thrift.test.Xception;

public class TestExceptionMessage {

  @Test
  public void testGeneratedExceptionHasMessage() {
    ExceptionWithoutFields e = new ExceptionWithoutFields();
    assertNotNull(e.getMessage());
    assertEquals(e.toString(), e.getMessage());
  }

  @Test
  public void testFieldNamedMessageIsKept() {
    assertEquals("boom", new Xception(1, "boom").getMessage());
  }
}

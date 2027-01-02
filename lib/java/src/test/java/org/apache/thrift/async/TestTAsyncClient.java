package org.apache.thrift.async;

import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.lang.reflect.Modifier;
import org.apache.thrift.TException;
import org.junit.jupiter.api.Test;
import thrift.test.Srv;
import thrift.test.Srv.AsyncClient;

public class TestTAsyncClient {
  @Test
  public void testRaisesExceptionWhenUsedConcurrently() throws Exception {
    TAsyncClientManager mockClientManager =
        new TAsyncClientManager() {
          @Override
          public void call(TAsyncMethodCall method) throws TException {
            // do nothing
          }
        };

    Srv.AsyncClient c = new AsyncClient(null, mockClientManager, null);
    c.Janky(0, null);
    assertThrows(IllegalStateException.class, c::checkReady);
  }

  // ___currentMethod is set on the caller thread and cleared on the manager thread, and
  // ___error is set on the manager thread and read on the caller thread. Without volatile
  // the caller may never see the clear, and checkReady() would throw forever. A visibility
  // race cannot be forced to fail, so this checks the declaration.
  @Test
  public void testStateSharedWithManagerThreadIsVolatile() throws Exception {
    for (String name : new String[] {"___currentMethod", "___error"}) {
      assertTrue(
          Modifier.isVolatile(TAsyncClient.class.getDeclaredField(name).getModifiers()),
          name + " must be volatile");
    }
  }
}

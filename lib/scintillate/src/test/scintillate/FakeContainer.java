package scintillate;

import jakarta.servlet.*;
import jakarta.servlet.http.*;
import java.io.*;
import java.lang.reflect.*;
import java.util.*;

// Stands in for a servlet container: one GET request through the servlet's public `service`.
public final class FakeContainer {
  public static String serve(HttpServlet servlet, String path) throws Exception {
    ByteArrayOutputStream bytes = new ByteArrayOutputStream();
    int[] status = {0};

    ServletInputStream in = new ServletInputStream() {
      public boolean isFinished() { return true; }
      public boolean isReady() { return true; }
      public void setReadListener(ReadListener listener) { }
      public int read() { return -1; }
    };

    ServletOutputStream out = new ServletOutputStream() {
      public boolean isReady() { return true; }
      public void setWriteListener(WriteListener listener) { }
      public void write(int b) { bytes.write(b); }
    };

    ClassLoader loader = FakeContainer.class.getClassLoader();

    HttpServletRequest request = (HttpServletRequest) Proxy.newProxyInstance(loader,
        new Class<?>[] { HttpServletRequest.class }, (proxy, method, args) -> switch (method.getName()) {
          case "getRequestURI" -> path;
          case "getQueryString" -> null;
          case "getHeaderNames", "getHeaders" -> Collections.emptyEnumeration();
          case "getMethod" -> "GET";
          case "getProtocol" -> "HTTP/1.1";
          case "getServerName" -> "localhost";
          case "getServerPort" -> 8080;
          case "getInputStream" -> in;
          default -> throw new UnsupportedOperationException(method.getName());
        });

    HttpServletResponse response = (HttpServletResponse) Proxy.newProxyInstance(loader,
        new Class<?>[] { HttpServletResponse.class }, (proxy, method, args) -> switch (method.getName()) {
          case "setStatus" -> { status[0] = (Integer) args[0]; yield null; }
          case "addHeader", "setHeader" -> null;
          case "getOutputStream" -> out;
          default -> throw new UnsupportedOperationException(method.getName());
        });

    servlet.service((ServletRequest) request, (ServletResponse) response);
    return status[0] + " " + bytes.toString("UTF-8");
  }
}

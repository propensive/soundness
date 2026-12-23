package degustation;

import java.util.function.BiConsumer;

import dotty.tools.dotc.CompilationUnit;
import dotty.tools.dotc.Compiler;
import dotty.tools.dotc.Driver;
import dotty.tools.dotc.core.Contexts.Context;
import dotty.tools.dotc.core.Phases.Phase;
import dotty.tools.dotc.fromtasty.ReadTasty;
import dotty.tools.dotc.fromtasty.TASTYCompiler;

import scala.collection.immutable.List;
import scala.collection.immutable.Nil$;

// The compiler as `Oracle` drives it: it reads TASTy files, and hands the units it read to a
// single phase. These are the subclasses of the compiler's own classes which that takes, written
// in Java because the compiler fails to capture-check a Scala subclass of `Phase` (a cyclic
// reference involving `ContextBase`), and the suite is compiled with capture checking.
public final class OracleDriver extends Driver {
  private final BiConsumer<List<CompilationUnit>, Context> inspect;

  public OracleDriver(BiConsumer<List<CompilationUnit>, Context> inspect) {
    this.inspect = inspect;
  }

  @Override
  public Compiler newCompiler(Context context) {
    return new Reader();
  }

  private static <element> List<element> one(element value) {
    return Nil$.MODULE$.$colon$colon(value);
  }

  @SuppressWarnings("unchecked")
  private static <element> List<element> none() {
    return (List<element>) (List<?>) Nil$.MODULE$;
  }

  private final class Atomization extends Phase {
    @Override
    public String phaseName() {
      return "atomize";
    }

    @Override
    public void run(Context context) {}

    @Override
    public List<CompilationUnit> runOn(List<CompilationUnit> units, Context context) {
      inspect.accept(units, context);
      return units;
    }
  }

  private final class Reader extends TASTYCompiler {
    @Override
    public List<List<Phase>> frontendPhases() {
      return one(one(new ReadTasty()));
    }

    @Override
    public List<List<Phase>> picklerPhases() {
      return none();
    }

    @Override
    public List<List<Phase>> transformPhases() {
      return none();
    }

    @Override
    public List<List<Phase>> backendPhases() {
      return one(one(new Atomization()));
    }
  }
}

// Lists what a platform's own Java library defines: every class, with what it extends, and
// every member which is not private, as a JVM class file would refer to it.
//
//   C <class> <superclass or -> <interfaces, comma-separated>
//   M <class> <name> <parameter descriptor> <static|instance>
//   F <class> <name>
import java.nio.ByteBuffer
import java.nio.file.{Files, Path, Paths}
import java.util.zip.ZipFile
import scala.jdk.CollectionConverters.*

object Surface:
  private val out = new java.io.PrintStream(new java.io.FileOutputStream(java.io.FileDescriptor.out), false, "UTF-8")

  def main(args: Array[String]): Unit =
    args.toList match
      case "sjsir" :: jar :: Nil => sjsir(jar)
      case "nir" :: jar :: Nil   => nir(jar)
      case _                     => sys.error("usage: Surface (sjsir|nir) <jar>")

    out.flush()

  private def slashed(name: String): String = name.replace('.', '/')

  private def sjsir(jar: String): Unit =
    import org.scalajs.ir.*, Trees.*, Types.*

    def descriptor(ref: TypeRef): String = ref match
      case PrimRef(tpe) => tpe match
        case VoidType    => "V"
        case BooleanType => "Z"
        case CharType    => "C"
        case ByteType    => "B"
        case ShortType   => "S"
        case IntType     => "I"
        case LongType    => "J"
        case FloatType   => "F"
        case DoubleType  => "D"
        case _           => "?"
      case ClassRef(name)            => s"L${slashed(name.nameString)};"
      case ArrayTypeRef(base, depth) => ("[" * depth) + descriptor(base)
      case _                         => "?"

    val zip = new ZipFile(jar)

    zip.entries.asScala.filter(_.getName.endsWith(".sjsir")).toList.sortBy(_.getName).foreach: entry =>
      val bytes = zip.getInputStream(entry).readAllBytes()
      val definition = Serializers.deserialize(ByteBuffer.wrap(bytes))
      val name = slashed(definition.className.nameString)
      val parent = definition.superClass.map { ident => slashed(ident.name.nameString) }.getOrElse("-")
      val interfaces = definition.interfaces.map { ident => slashed(ident.name.nameString) }.mkString(",")
      out.println(s"C\t$name\t$parent\t$interfaces")

      definition.methods.foreach: method =>
        val namespace = method.flags.namespace
        val method0 = method.name.name

        if !namespace.isPrivate && !method0.isReflectiveProxy then
          val simple = method0.simpleName.nameString
          val parameters = method0.paramTypeRefs.map(descriptor).mkString("(", "", ")")
          out.println(s"M\t$name\t$simple\t$parameters\t${if namespace.isStatic then "static" else "instance"}")

      definition.fields.foreach:
        case field: FieldDef => out.println(s"F\t$name\t${field.name.name.simpleName.nameString}")
        case _               => ()

  private def nir(jar: String): Unit =
    import scala.scalanative.nir.*
    import scala.scalanative.io.VirtualDirectory
    import scala.scalanative.util.Scope

    def descriptor(tpe: Type): String = tpe match
      case Type.Unit            => "V"
      case Type.Bool            => "Z"
      case Type.Char            => "C"
      case Type.Byte            => "B"
      case Type.Short           => "S"
      case Type.Int             => "I"
      case Type.Long            => "J"
      case Type.Float           => "F"
      case Type.Double          => "D"
      case Type.Ref(name, _, _) => s"L${slashed(name.id)};"
      case Type.Array(inner, _) => "[" + descriptor(inner)
      case _                    => "?"

    def member(name: Global.Member): Unit =
      val owner = slashed(name.owner.id)

      name.sig.unmangled match
        case Sig.Method(id, types, scope) if scope.isPublic =>
          val parameters = types.init.map(descriptor).mkString("(", "", ")")
          out.println(s"M\t$owner\t$id\t$parameters\t${if scope.isStatic then "static" else "instance"}")

        case Sig.Ctor(types) =>
          out.println(s"M\t$owner\t<init>\t${types.map(descriptor).mkString("(", "", ")")}\tinstance")

        case Sig.Field(id, scope) if scope.isPublic =>
          out.println(s"F\t$owner\t$id")

        case _ =>
          ()

    def top(name: Global.Top, parent: Option[Global.Top], traits: Seq[Global.Top]): Unit =
      val parent0 = parent.map { parent => slashed(parent.id) }.getOrElse("-")
      out.println(s"C\t${slashed(name.id)}\t$parent0\t${traits.map { name => slashed(name.id) }.mkString(",")}")

    Scope: scope =>
      val directory = VirtualDirectory.real(Paths.get(jar))(using scope)

      directory.files.filter(_.toString.endsWith(".nir")).sortBy(_.toString).foreach: path =>
        serialization.deserializeBinary(directory, path).foreach:
          case Defn.Class(_, name, parent, traits)  => top(name, parent, traits)
          case Defn.Module(_, name, parent, traits) => top(name, parent, traits)
          case Defn.Trait(_, name, traits)          => top(name, None, traits)
          case Defn.Define(_, name, _, _, _)        => member(name)
          case Defn.Declare(_, name, _)             => member(name)
          case Defn.Var(_, name, _, _)              => member(name)
          case Defn.Const(_, name, _, _)            => member(name)

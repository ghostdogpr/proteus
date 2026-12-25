package proteus

import zio.blocks.schema.*
import zio.blocks.schema.Schema
import zio.test.*

import proteus.Modifiers.*
import proteus.ProtoIR.{CompilationUnit, Statement}
import proteus.internal.Renderer

object ProtobufRenderSpec extends ZIOSpecDefault {

  val deriver                    = ProtobufDeriver
  val deriverWithOptionalAsOneOf = deriver.enable(ProtobufDeriver.DerivationFlag.OptionalAsOneOf)
  val deriverWithAutoPrefixEnums = deriver.enable(ProtobufDeriver.DerivationFlag.AutoPrefixEnums)
  val deriverWithNestedOneOf     = deriver.enable(ProtobufDeriver.DerivationFlag.NestedOneOf)

  def renderCodec[A](codec: ProtobufCodec[A], packageName: String = "test"): String = {
    val rawDefs         = ProtobufCodec.findTopLevelDefs(codec)
    val topLevelDefs    = ProtobufCodec.qualifyReferences(ProtobufCodec.relocateNestedIn(rawDefs), ProtobufCodec.nestedInPaths(rawDefs))
    val statements      = topLevelDefs.map(Statement.TopLevelStatement(_)).distinct
    val compilationUnit = CompilationUnit(Some(packageName), statements, List.empty)
    Renderer.render(compilationUnit)
  }

  def spec = suite("ProtobufRenderSpec")(
    suite("Basic Rendering")(
      test("simple message renders correctly") {
        case class SimpleMessage(id: Int, name: String, active: Boolean) derives Schema
        val codec    = Schema[SimpleMessage].derive(deriver)
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message SimpleMessage {
    int32 id = 1;
    string name = 2;
    bool active = 3;
}
"""

        assertTrue(rendered == expected)
      },
      test("field names with acronyms and digits are split at word boundaries") {
        case class Links(userID: Int, URL: String, s3URLPath: String, sha256Hash: String, address2Line: String, already_snake: Int) derives Schema

        val rendered = renderCodec(Schema[Links].derive(deriver))
        val expected = """syntax = "proto3";

package test;

message Links {
    int32 user_id = 1;
    string url = 2;
    string s3_url_path = 3;
    string sha256_hash = 4;
    string address2_line = 5;
    int32 already_snake = 6;
}
"""

        assertTrue(rendered == expected)
      },
      test("enum renders correctly") {
        enum Status derives Schema { case Active, Inactive, Pending }
        case class StatusMessage(status: Status) derives Schema
        val codec    = Schema[StatusMessage].derive(deriver)
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message StatusMessage {
    Status status = 1;
}

enum Status {
    ACTIVE = 0;
    INACTIVE = 1;
    PENDING = 2;
}
"""

        assertTrue(rendered == expected)
      },
      test("optional field renders correctly") {
        case class OptionalMessage(id: Int, value: Option[String]) derives Schema
        val codec    = Schema[OptionalMessage].derive(deriver)
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message OptionalMessage {
    int32 id = 1;
    optional string value = 2;
}
"""

        assertTrue(rendered == expected)
      },
      test("nested message renders correctly") {
        case class Inner(value: String) derives Schema
        case class Outer(id: Int, inner: Inner) derives Schema
        val codec    = Schema[Outer].derive(deriver)
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message Outer {
    int32 id = 1;
    Inner inner = 2;
}

message Inner {
    string value = 1;
}
"""

        assertTrue(rendered == expected)
      },
      test("oneof variant renders correctly") {
        enum ContactMethod derives Schema {
          case Email(address: String)
          case Phone(number: String, country: String)
        }
        case class ContactMessage(contact: ContactMethod) derives Schema
        val codec    = Schema[ContactMessage].derive(deriver)
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message ContactMessage {
    ContactMethod contact = 1;
}

message ContactMethod {
    oneof value {
        Email email = 1;
        Phone phone = 2;
    }
}

message Email {
    string address = 1;
}

message Phone {
    string number = 1;
    string country = 2;
}
"""

        assertTrue(rendered == expected)
      },
      test("bytes primitive renders correctly") {
        case class BytesMessage(id: Int, data: Array[Byte], optionalData: Option[Array[Byte]]) derives Schema
        val codec    = Schema[BytesMessage].derive(deriver)
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message BytesMessage {
    int32 id = 1;
    bytes data = 2;
    optional bytes optional_data = 3;
}
"""

        assertTrue(rendered == expected)
      },
      test("map field with primitive key renders correctly") {
        case class MapMessage(id: Int, data: Map[String, Int]) derives Schema
        val codec    = Schema[MapMessage].derive(deriver)
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message MapMessage {
    int32 id = 1;
    map<string, int32> data = 2;
}
"""

        assertTrue(rendered == expected)
      },
      test("map field with nested message value renders correctly") {
        case class Inner(value: String) derives Schema
        case class MapMessage(id: Int, data: Map[String, Inner]) derives Schema
        val codec    = Schema[MapMessage].derive(deriver.modifier[Inner](nested))
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message MapMessage {
    message Inner {
        string value = 1;
    }

    int32 id = 1;
    map<string, Inner> data = 2;
}
"""

        assertTrue(rendered == expected)
      },
      test("map field with message key renders correctly") {
        case class KeyMessage(value: String) derives Schema
        case class MapMessage(id: Int, data: Map[KeyMessage, Int]) derives Schema
        val codec    = Schema[MapMessage].derive(deriver)
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message MapMessage {
    message KeyMessageIntEntry {
        KeyMessage key = 1;
        int32 value = 2;
    }

    int32 id = 1;
    repeated KeyMessageIntEntry data = 2;
}

message KeyMessage {
    string value = 1;
}
"""

        assertTrue(rendered == expected)
      },
      test("map field with optional value should render correctly") {
        case class MapWithOptionalValue(map: Map[Int, Option[Int]]) derives Schema
        val codec    = Schema[MapWithOptionalValue].derive(deriver)
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message MapWithOptionalValue {
    message IntOptionIntEntry {
        int32 key = 1;
        optional int32 value = 2;
    }

    repeated IntOptionIntEntry map = 1;
}
"""
        assertTrue(rendered == expected)
      }
    ),
    suite("Modifier Rendering")(
      test("customizeMessages does not see excluded fields") {
        case class MessageWithExcluded(id: Int, secret: String) derives Schema
        val names = List.newBuilder[ProtoIR.MessageElement]
        val codec = Schema[MessageWithExcluded].derive(
          deriver.modifier[MessageWithExcluded]("secret", excluded).customizeMessages { m => names ++= m.elements; m }
        )
        codec.render(): Unit

        assertTrue(!names.result().contains(ProtoIR.excludedMessageElement))
      },
      test("a type used by several fields is defined once") {
        case class Address(street: String) derives Schema
        case class Person(home: Address, work: Address) derives Schema
        val codec = Schema[Person].derive(deriver)

        assertTrue(codec.render().split("message Address").length == 2)
      },
      test("proteus nested modifier creates nested message") {
        case class NestedData(value: String) derives Schema
        case class MessageWithNested(id: Int, data: NestedData) derives Schema

        val codec    = Schema[MessageWithNested].derive(deriver.modifier[NestedData](nested))
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message MessageWithNested {
    message NestedData {
        string value = 1;
    }

    int32 id = 1;
    NestedData data = 2;
}
"""

        assertTrue(rendered == expected)
      },
      test("proteus nestedIn modifier places type inside chosen ancestor") {
        case class NestedInnerC(value: String) derives Schema
        case class NestedMidB(c: NestedInnerC) derives Schema
        case class NestedOuterA(b: NestedMidB) derives Schema

        val codec    = Schema[NestedOuterA].derive(deriver.modifier[NestedInnerC](nestedIn[NestedOuterA]))
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message NestedOuterA {
    message NestedInnerC {
        string value = 1;
    }

    NestedMidB b = 1;
}

message NestedMidB {
    NestedOuterA.NestedInnerC c = 1;
}
"""

        assertTrue(rendered == expected)
      },
      test("proteus nestedIn modifier honors rename on the target") {
        case class RenamedInnerC(value: String) derives Schema
        case class RenamedMidB(c: RenamedInnerC) derives Schema
        case class RenamedOuterA(b: RenamedMidB) derives Schema

        val codec    = Schema[RenamedOuterA].derive(
          deriver
            .modifier[RenamedOuterA](rename("RealOuter"))
            .modifier[RenamedInnerC](nestedIn[RenamedOuterA])
        )
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message RealOuter {
    message RenamedInnerC {
        string value = 1;
    }

    RenamedMidB b = 1;
}

message RenamedMidB {
    RealOuter.RenamedInnerC c = 1;
}
"""

        assertTrue(rendered == expected)
      },
      test("proteus nestedIn modifier reaches through List") {
        case class DeepInnerC(value: String) derives Schema
        case class DeepMidB(c: List[DeepInnerC]) derives Schema
        case class DeepOuterA(b: DeepMidB) derives Schema

        val codec    = Schema[DeepOuterA].derive(deriver.modifier[DeepInnerC](nestedIn[DeepOuterA]))
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message DeepOuterA {
    message DeepInnerC {
        string value = 1;
    }

    DeepMidB b = 1;
}

message DeepMidB {
    repeated DeepOuterA.DeepInnerC c = 1;
}
"""

        assertTrue(rendered == expected)
      },
      test("proteus nestedIn chain produces doubly-qualified reference") {
        case class DoubleLeaf(value: String) derives Schema
        case class DoubleMid(leaf: DoubleLeaf) derives Schema
        case class DoubleTop(mid: DoubleMid) derives Schema
        case class DoubleSibling(leaf: DoubleLeaf) derives Schema
        case class DoubleRoot(top: DoubleTop, sibling: DoubleSibling) derives Schema

        val codec    = Schema[DoubleRoot].derive(
          deriver
            .modifier[DoubleMid](nestedIn[DoubleTop])
            .modifier[DoubleLeaf](nestedIn[DoubleMid])
        )
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message DoubleRoot {
    DoubleTop top = 1;
    DoubleSibling sibling = 2;
}

message DoubleTop {
    message DoubleMid {
        message DoubleLeaf {
            string value = 1;
        }

        DoubleLeaf leaf = 1;
    }

    DoubleMid mid = 1;
}

message DoubleSibling {
    DoubleTop.DoubleMid.DoubleLeaf leaf = 1;
}
"""

        assertTrue(rendered == expected)
      },
      test("proteus nestedIn modifier leaves type at top level when target is not reachable") {
        case class LonelyInner(value: String) derives Schema
        case class UnrelatedRoot(inner: LonelyInner) derives Schema
        case class MissingAncestor(x: Int) derives Schema

        val codec    = Schema[UnrelatedRoot].derive(deriver.modifier[LonelyInner](nestedIn[MissingAncestor]))
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message UnrelatedRoot {
    LonelyInner inner = 1;
}

message LonelyInner {
    string value = 1;
}
"""

        assertTrue(rendered == expected)
      },
      test("proteus oneof modifier forces oneOf instead of enum") {
        enum ForceOneOf derives Schema { case First, Second, Third }
        case class MessageWithOneOf(choice: ForceOneOf) derives Schema

        val codec    = Schema[MessageWithOneOf].derive(deriver.modifier[ForceOneOf](oneOf))
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message MessageWithOneOf {
    ForceOneOf choice = 1;
}

message ForceOneOf {
    oneof value {
        First first = 1;
        Second second = 2;
        Third third = 3;
    }
}

message First {}

message Second {}

message Third {}
"""

        assertTrue(rendered == expected)
      },
      test("proteus oneof inline modifier inlines variant into parent message") {
        enum InlineContact derives Schema {
          case Email(address: String)
          case Phone(number: String)
        }
        case class MessageWithInline(contact: InlineContact) derives Schema

        val codec    = Schema[MessageWithInline].derive(deriver.modifier[InlineContact](oneOf(OneOfFlag.Inline)))
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message MessageWithInline {
    oneof contact {
        Email email = 1;
        Phone phone = 2;
    }
}

message Email {
    string address = 1;
}

message Phone {
    string number = 1;
}
"""

        assertTrue(rendered == expected)
      },
      test("proteus oneof inline modifier with transform") {
        enum ContactType derives Schema {
          case Email(address: String)
          case Phone(number: String)
        }

        case class ContactWrapper(contact: ContactType) derives Schema
        case class MessageWithContact(id: Int, contact: ContactWrapper) derives Schema

        val transformedCodec: ProtobufCodec[ContactWrapper] =
          Schema[ContactType]
            .derive(deriver.modifier[ContactType](oneOf(OneOfFlag.Inline)))
            .transform[ContactWrapper](contact => ContactWrapper(contact), wrapper => wrapper.contact)

        val parentCodec = Schema[MessageWithContact].derive(deriver.instance(transformedCodec))

        val rendered = renderCodec(parentCodec)

        val expected = """syntax = "proto3";

package test;

message MessageWithContact {
    int32 id = 1;
    oneof contact {
        Email email = 2;
        Phone phone = 3;
    }
}

message Email {
    string address = 1;
}

message Phone {
    string number = 1;
}
"""

        assertTrue(rendered == expected)
      },
      test("proteus oneof nested modifier creates nested messages in oneOf") {
        enum NestedContact derives Schema {
          case Email(address: String)
          case Phone(number: String, country: String)
        }
        case class ContactMessage(contact: NestedContact) derives Schema

        val codec    = Schema[ContactMessage].derive(deriver.modifier[NestedContact](oneOf(OneOfFlag.Nested)))
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message ContactMessage {
    NestedContact contact = 1;
}

message NestedContact {
    message Email {
        string address = 1;
    }

    message Phone {
        string number = 1;
        string country = 2;
    }

    oneof value {
        Email email = 1;
        Phone phone = 2;
    }
}
"""

        assertTrue(rendered == expected)
      },
      test("proteus oneof nested vs regular oneof behavior") {
        enum RegularContact derives Schema {
          case Email(address: String)
          case Phone(number: String)
        }

        enum NestedContact derives Schema {
          case Email(address: String)
          case Phone(number: String)
        }

        case class RegularMessage(contact: RegularContact) derives Schema
        case class NestedMessage(contact: NestedContact) derives Schema

        val regularCodec    = Schema[RegularMessage].derive(deriver)
        val nestedCodec     = Schema[NestedMessage].derive(deriver.modifier[NestedContact](oneOf(OneOfFlag.Nested)))
        val regularRendered = renderCodec(regularCodec)
        val nestedRendered  = renderCodec(nestedCodec)

        val expectedRegular = """syntax = "proto3";

package test;

message RegularMessage {
    RegularContact contact = 1;
}

message RegularContact {
    oneof value {
        Email email = 1;
        Phone phone = 2;
    }
}

message Email {
    string address = 1;
}

message Phone {
    string number = 1;
}
"""

        val expectedNested = """syntax = "proto3";

package test;

message NestedMessage {
    NestedContact contact = 1;
}

message NestedContact {
    message Email {
        string address = 1;
    }

    message Phone {
        string number = 1;
    }

    oneof value {
        Email email = 1;
        Phone phone = 2;
    }
}
"""

        assertTrue(regularRendered == expectedRegular) &&
          assertTrue(nestedRendered == expectedNested)
      },
      test("proteus reserved modifier skips reserved field numbers") {
        case class ReservedMessage(id: Int, name: String, value: String, active: Boolean) derives Schema

        val codec    = Schema[ReservedMessage].derive(deriver.modifier[ReservedMessage](reserved(2, 4, 6)))
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message ReservedMessage {
    reserved 2, 4, 6;

    int32 id = 1;
    string name = 3;
    string value = 5;
    bool active = 7;
}
"""

        assertTrue(rendered == expected)
      },
      test("proteus reserved modifier forces a field number") {
        case class ReservedMessage(id: Int, name: String, value: String, active: Boolean) derives Schema

        val codec    = Schema[ReservedMessage].derive(deriver.modifier[ReservedMessage]("name", reserved(6)))
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message ReservedMessage {
    int32 id = 1;
    string value = 2;
    bool active = 3;
    string name = 6;
}
"""

        assertTrue(rendered == expected)
      },
      test("proteus field helper applies modifiers to multiple terms in one call") {
        case class MultiComment(cards: Int, maxFloorsCompleted: Int, other: String) derives Schema

        val codec    = Schema[MultiComment].derive(
          deriver.modifier[MultiComment](
            field("cards", comment("Actual message contents")),
            field("maxFloorsCompleted", comment("0 means never."))
          )
        )
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message MultiComment {
    int32 cards = 1; // Actual message contents
    int32 max_floors_completed = 2; // 0 means never.
    string other = 3;
}
"""

        assertTrue(rendered == expected)
      },
      test("proteus reservedFrom modifier forces a field number and advances subsequent fields") {
        case class ReservedFromMessage(id: Int, name: String, value: String, active: Boolean) derives Schema

        val codec    = Schema[ReservedFromMessage].derive(deriver.modifier[ReservedFromMessage]("name", reservedFrom(6)))
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message ReservedFromMessage {
    int32 id = 1;
    string name = 6;
    string value = 7;
    bool active = 8;
}
"""

        assertTrue(rendered == expected)
      },
      test("proteus reservedFrom modifier forces an enum case number and advances subsequent cases") {
        enum ReservedFromEnum derives Schema { case Name, Value, Active }

        val codec    = Schema[ReservedFromEnum].derive(deriver.modifier[ReservedFromEnum]("Value", reservedFrom(6)))
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

enum ReservedFromEnum {
    NAME = 0;
    VALUE = 6;
    ACTIVE = 7;
}
"""

        assertTrue(rendered == expected)
      },
      test("proteus reservedFrom modifier forces a oneof case number and advances subsequent cases") {
        enum ReservedFromOneOf derives Schema {
          case Name(name: String)
          case Value(value: String)
          case Active(value: String)
        }

        val codec    =
          Schema[ReservedFromOneOf].derive(deriver.modifier[ReservedFromOneOf]("Value", reservedFrom(6)))
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message ReservedFromOneOf {
    oneof value {
        Name name = 1;
        Value value = 6;
        Active active = 7;
    }
}

message Name {
    string name = 1;
}

message Value {
    string value = 1;
}

message Active {
    string value = 1;
}
"""

        assertTrue(rendered == expected)
      },
      test("proteus reserved modifier forces a enum case number") {
        enum ReservedEnum derives Schema { case Name, Value, Active }

        val codec    = Schema[ReservedEnum].derive(deriver.modifier[ReservedEnum]("Value", reserved(6)))
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

enum ReservedEnum {
    NAME = 0;
    ACTIVE = 1;
    VALUE = 6;
}
"""

        assertTrue(rendered == expected)
      },
      test("proteus reserved modifier forces a oneof field number") {
        enum ReservedOneOf derives Schema {
          case Name(name: String)
          case Value(value: String)
          case Active(value: String)
        }

        val codec    =
          Schema[ReservedOneOf].derive(deriver.modifier[ReservedOneOf]("Value", reserved(6)))
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message ReservedOneOf {
    oneof value {
        Name name = 1;
        Active active = 2;
        Value value = 6;
    }
}

message Name {
    string name = 1;
}

message Value {
    string value = 1;
}

message Active {
    string value = 1;
}
"""

        assertTrue(rendered == expected)
      },
      test("proteus reserved modifier on inline oneOf field controls case indexes") {
        enum ContactType derives Schema {
          case Email(address: String)
          case Phone(number: String)
        }
        case class ContactMessage(
          id: Int,
          contact: ContactType,
          contact2: ContactType,
          test: String
        ) derives Schema

        val codec    = Schema[ContactMessage].derive(
          deriver
            .modifier[ContactType](oneOf(OneOfFlag.Inline))
            .modifier[ContactMessage]("contact", reserved(2, 5))
            .modifier[ContactMessage]("contact2", reserved(3, 6))
        )
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message ContactMessage {
    int32 id = 1;
    oneof contact {
        Email email = 2;
        Phone phone = 5;
    }
    oneof contact2 {
        Email email = 3;
        Phone phone = 6;
    }
    string test = 4;
}

message Email {
    string address = 1;
}

message Phone {
    string number = 1;
}
"""

        assertTrue(rendered == expected)
      },
      test("proteus rename modifier renames type") {
        case class User(id: Int, name: String) derives Schema
        case class UserMessage(user: User) derives Schema

        val codec    = Schema[UserMessage].derive(deriver.modifier[User](rename("RenamedUser")))
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message UserMessage {
    RenamedUser user = 1;
}

message RenamedUser {
    int32 id = 1;
    string name = 2;
}
"""

        assertTrue(rendered == expected)
      },
      test("proteus rename modifier renames record fields") {
        case class FieldRenameTest(id: Int, name: String, active: Boolean) derives Schema

        val codec    = Schema[FieldRenameTest].derive(
          deriver
            .modifier[FieldRenameTest]("id", rename("identifier"))
            .modifier[FieldRenameTest]("name", rename("full_name"))
        )
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message FieldRenameTest {
    int32 identifier = 1;
    string full_name = 2;
    bool active = 3;
}
"""

        assertTrue(rendered == expected)
      },
      test("proteus rename modifier renames enum members") {
        enum Status derives Schema { case Active, Inactive, Pending }
        case class StatusRenameTest(status: Status) derives Schema

        val codec    = Schema[StatusRenameTest].derive(
          deriver
            .modifier[Status]("Active", rename("ACTIVE_STATUS"))
            .modifier[Status]("Inactive", rename("INACTIVE_STATUS"))
        )
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message StatusRenameTest {
    Status status = 1;
}

enum Status {
    ACTIVE_STATUS = 0;
    INACTIVE_STATUS = 1;
    PENDING = 2;
}
"""

        assertTrue(rendered == expected)
      },
      test("proteus oneOfName modifier renames the oneof wrapper on a sum type") {
        sealed trait Commission derives Schema
        object Commission {
          case class Sealed(id: Int) extends Commission
          case class Task(id: Int)   extends Commission
        }
        case class CommissionMessage(c: Commission) derives Schema

        val codec    = Schema[CommissionMessage].derive(deriver.modifier[Commission](oneOfName("quest")))
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message CommissionMessage {
    Commission c = 1;
}

message Commission {
    oneof quest {
        Sealed sealed = 1;
        Task task = 2;
    }
}

message Sealed {
    int32 id = 1;
}

message Task {
    int32 id = 1;
}
"""

        assertTrue(rendered == expected)
      },
      test("proteus oneOfName modifier renames the oneof wrapper on an optional field") {
        case class Parts(n: Int) derives Schema
        case class PartsOptional(attachedParts: Option[Parts]) derives Schema

        val codec    = Schema[PartsOptional].derive(
          deriverWithOptionalAsOneOf.modifier[PartsOptional]("attachedParts", oneOfName("value"))
        )
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message PartsOptional {
    oneof value {
        Empty no_attached_parts = 1;
        Parts attached_parts_value = 2;
    }
}

message Empty {}

message Parts {
    int32 n = 1;
}
"""

        assertTrue(rendered == expected)
      },
      test("proteus oneOfNoneName and oneOfSomeName modifiers rename oneof cases for an optional field") {
        case class AvatarCookie(flavor: String) derives Schema
        case class AvatarCookieMessage(avatarCookie: Option[AvatarCookie]) derives Schema

        val codec    = Schema[AvatarCookieMessage].derive(
          deriverWithOptionalAsOneOf
            .modifier[AvatarCookieMessage]("avatarCookie", oneOfNoneName("no_cookie"))
            .modifier[AvatarCookieMessage]("avatarCookie", oneOfSomeName("cookie"))
        )
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message AvatarCookieMessage {
    oneof avatar_cookie {
        Empty no_cookie = 1;
        AvatarCookie cookie = 2;
    }
}

message Empty {}

message AvatarCookie {
    string flavor = 1;
}
"""

        assertTrue(rendered == expected)
      },
      test("proteus enum prefix modifier adds prefix to enum members") {
        enum Priority derives Schema { case Low, Medium, High }
        case class PriorityMessage(priority: Priority) derives Schema

        val codec    = Schema[PriorityMessage].derive(deriver.modifier[Priority](enumPrefix("STATUS")))
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message PriorityMessage {
    Priority priority = 1;
}

enum Priority {
    STATUS_LOW = 0;
    STATUS_MEDIUM = 1;
    STATUS_HIGH = 2;
}
"""

        assertTrue(rendered == expected)
      },
      test("proteus excluded modifier excludes field from rendered proto") {
        case class MessageWithExcluded(id: Int, name: String, excluded: String) derives Schema
        val codec    = Schema[MessageWithExcluded].derive(deriver.modifier[MessageWithExcluded]("excluded", excluded))
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message MessageWithExcluded {
    int32 id = 1;
    string name = 2;
}
"""

        assertTrue(rendered == expected)
      },
      test("proteus excluded modifier excludes enum cases from rendered proto") {
        enum StatusWithExcluded derives Schema {
          case Active
          case Inactive
          case Pending
        }
        case class StatusMessage(status: StatusWithExcluded) derives Schema
        val codec    = Schema[StatusMessage].derive(deriver.modifier[StatusWithExcluded]("Inactive", excluded))
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message StatusMessage {
    StatusWithExcluded status = 1;
}

enum StatusWithExcluded {
    ACTIVE = 0;
    PENDING = 1;
}
"""

        assertTrue(rendered == expected)
      },
      test("proteus excluded modifier excludes variant cases from rendered proto") {
        enum ContactWithExcluded derives Schema {
          case Email(address: String)
          case Phone(number: String)
          case Slack(workspace: String)
        }
        case class ContactMessage(contact: ContactWithExcluded) derives Schema
        val codec    = Schema[ContactMessage].derive(deriver.modifier[ContactWithExcluded]("Phone", excluded))
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message ContactMessage {
    ContactWithExcluded contact = 1;
}

message ContactWithExcluded {
    oneof value {
        Email email = 1;
        Slack slack = 2;
    }
}

message Email {
    string address = 1;
}

message Slack {
    string workspace = 1;
}
"""

        assertTrue(rendered == expected)
      },
      test("proteus comment modifier renders field comments") {
        case class MessageWithComments(id: Int, name: String, email: String) derives Schema

        val codec    = Schema[MessageWithComments].derive(
          deriver
            .modifier[MessageWithComments]("id", comment("User identifier"))
            .modifier[MessageWithComments]("name", comment("User's display name"))
        )
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message MessageWithComments {
    int32 id = 1; // User identifier
    string name = 2; // User's display name
    string email = 3;
}
"""

        assertTrue(rendered == expected)
      },
      test("proteus comment modifier renders type-level comments") {
        case class UserProfile(
          id: Int,
          name: String
        ) derives Schema

        enum UserStatus derives Schema {
          case Active, Inactive, Suspended
        }
        case class MessageWithEnums(profile: UserProfile, status: UserStatus) derives Schema

        val codec    = Schema[MessageWithEnums].derive(
          deriver
            .modifier[UserProfile](comment("User profile information"))
            .modifier[UserStatus](comment("Status levels for users"))
        )
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message MessageWithEnums {
    UserProfile profile = 1;
    UserStatus status = 2;
}

// User profile information
message UserProfile {
    int32 id = 1;
    string name = 2;
}

// Status levels for users
enum UserStatus {
    ACTIVE = 0;
    INACTIVE = 1;
    SUSPENDED = 2;
}
"""

        assertTrue(rendered == expected)
      },
      test("proteus comment modifier renders both type-level and field-level comments") {
        case class FullUser(id: Int, name: String, email: String) derives Schema

        val codec    = Schema[FullUser].derive(
          deriver
            .modifier[FullUser](comment("Complete user information"))
            .modifier[FullUser]("id", comment("Unique user identifier"))
            .modifier[FullUser]("name", comment("Display name"))
        )
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

// Complete user information
message FullUser {
    int32 id = 1; // Unique user identifier
    string name = 2; // Display name
    string email = 3;
}
"""

        assertTrue(rendered == expected)
      },
      test("proteus comment modifier renders oneof comments") {
        enum ContactMethod derives Schema {
          case Email(address: String)
          case Phone(number: String)
        }
        case class ContactMessage(contact: ContactMethod) derives Schema

        val codec    = Schema[ContactMessage].derive(
          deriver
            .modifier[ContactMethod](oneOf(OneOfFlag.Inline))
            .modifier[ContactMethod](comment("Preferred contact method"))
        )
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message ContactMessage {
    // Preferred contact method
    oneof contact {
        Email email = 1;
        Phone phone = 2;
    }
}

message Email {
    string address = 1;
}

message Phone {
    string number = 1;
}
"""

        assertTrue(rendered == expected)
      },
      test("proteus comment modifier renders multiline type-level comments") {
        case class UserData(id: Int, name: String) derives Schema

        val codec    = Schema[UserData].derive(
          deriver.modifier[UserData](comment("User data structure\nContains basic user information\nUsed for authentication"))
        )
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

// User data structure
// Contains basic user information
// Used for authentication
message UserData {
    int32 id = 1;
    string name = 2;
}
"""

        assertTrue(rendered == expected)
      },
      test("proteus comment modifier renders multiline field comments") {
        case class DataMessage(id: Int, description: String) derives Schema

        val codec    = Schema[DataMessage].derive(
          deriver
            .modifier[DataMessage]("description", comment("Long description field\nCan contain multiple lines\nMay include detailed information"))
        )
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message DataMessage {
    int32 id = 1;
    // Long description field
    // Can contain multiple lines
    // May include detailed information
    string description = 2;
}
"""

        assertTrue(rendered == expected)
      },
      test("proteus comment modifier renders multiline enum comments") {
        enum Priority derives Schema { case Low, Medium, High }
        case class Task(priority: Priority) derives Schema

        val codec    = Schema[Task].derive(
          deriver.modifier[Priority](comment("Task priority levels\nUsed to determine urgency\nAffects processing order"))
        )
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message Task {
    Priority priority = 1;
}

// Task priority levels
// Used to determine urgency
// Affects processing order
enum Priority {
    LOW = 0;
    MEDIUM = 1;
    HIGH = 2;
}
"""

        assertTrue(rendered == expected)
      },
      test("proteus comment modifier renders single-line enum element comments") {
        enum Status derives Schema { case Active, Inactive, Pending }
        case class StatusMessage(status: Status) derives Schema

        val codec    = Schema[StatusMessage].derive(
          deriver
            .modifier[Status]("Active", comment("Currently active"))
            .modifier[Status]("Inactive", comment("Temporarily disabled"))
        )
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message StatusMessage {
    Status status = 1;
}

enum Status {
    ACTIVE = 0; // Currently active
    INACTIVE = 1; // Temporarily disabled
    PENDING = 2;
}
"""

        assertTrue(rendered == expected)
      },
      test("proteus comment modifier renders multiline enum element comments") {
        enum Priority derives Schema { case Low, Medium, High }
        case class Task(priority: Priority) derives Schema

        val codec    = Schema[Task].derive(
          deriver
            .modifier[Priority]("Low", comment("Low priority task\nProcessed when resources available\nNot urgent"))
            .modifier[Priority]("High", comment("High priority task\nProcessed immediately"))
        )
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message Task {
    Priority priority = 1;
}

enum Priority {
    // Low priority task
    // Processed when resources available
    // Not urgent
    LOW = 0;
    MEDIUM = 1;
    // High priority task
    // Processed immediately
    HIGH = 2;
}
"""

        assertTrue(rendered == expected)
      }
    ),
    suite("Derivation Flags")(
      test("OptionalAsOneOf flag renders optional fields as oneOf") {
        case class StandardOptional(id: Int, value: Option[String]) derives Schema
        case class OneOfOptional(id: Int, value: Option[String]) derives Schema

        val standardCodec = Schema[StandardOptional].derive(deriver)
        val oneOfCodec    = Schema[OneOfOptional].derive(deriverWithOptionalAsOneOf)

        val standardRendered = renderCodec(standardCodec)
        val oneOfRendered    = renderCodec(oneOfCodec)

        val expectedStandard = """syntax = "proto3";

package test;

message StandardOptional {
    int32 id = 1;
    optional string value = 2;
}
"""

        val expectedOneOf = """syntax = "proto3";

package test;

message OneOfOptional {
    int32 id = 1;
    oneof value {
        Empty no_value = 2;
        string value_value = 3;
    }
}

message Empty {}
"""

        assertTrue(standardRendered == expectedStandard) &&
          assertTrue(oneOfRendered == expectedOneOf)
      },
      test("oneOf modifier on optional field renders as oneOf") {
        case class FieldOneOf(value: Option[String], other: Option[Int]) derives Schema

        val codec    = Schema[FieldOneOf].derive(deriver.modifier[FieldOneOf]("value", oneOf))
        val rendered = renderCodec(codec)

        val expected = """syntax = "proto3";

package test;

message FieldOneOf {
    oneof value {
        Empty no_value = 1;
        string value_value = 2;
    }
    optional int32 other = 3;
}

message Empty {}
"""

        assertTrue(rendered == expected)
      },
      test("NestedOneOf flag creates nested messages for enum variants") {
        enum Contact derives Schema {
          case Email(address: String)
          case Phone(number: String, country: String)
        }
        case class ContactMessage(contact: Contact) derives Schema

        val standardCodec = Schema[ContactMessage].derive(deriver)
        val nestedCodec   = Schema[ContactMessage].derive(deriverWithNestedOneOf)

        val standardRendered = renderCodec(standardCodec)
        val nestedRendered   = renderCodec(nestedCodec)

        val expectedStandard = """syntax = "proto3";

package test;

message ContactMessage {
    Contact contact = 1;
}

message Contact {
    oneof value {
        Email email = 1;
        Phone phone = 2;
    }
}

message Email {
    string address = 1;
}

message Phone {
    string number = 1;
    string country = 2;
}
"""

        val expectedNested = """syntax = "proto3";

package test;

message ContactMessage {
    Contact contact = 1;
}

message Contact {
    message Email {
        string address = 1;
    }

    message Phone {
        string number = 1;
        string country = 2;
    }

    oneof value {
        Email email = 1;
        Phone phone = 2;
    }
}
"""

        assertTrue(standardRendered == expectedStandard) &&
          assertTrue(nestedRendered == expectedNested)
      },
      test("NestedOneOf flag creates nested messages for enum variants except when unnested modifier is used") {
        enum Contact derives Schema {
          case Email(address: String)
          case Phone(number: String, country: String)
        }
        object Contact              {
          given Schema[Email] = Schema.derived
          given Schema[Phone] = Schema.derived
        }
        case class ContactMessage(contact: Contact) derives Schema

        val nestedCodec    = Schema[ContactMessage].derive(deriverWithNestedOneOf.modifier[Contact.Email](unnested))
        val nestedRendered = renderCodec(nestedCodec)

        val expectedNested = """syntax = "proto3";

package test;

message ContactMessage {
    Contact contact = 1;
}

message Contact {
    message Phone {
        string number = 1;
        string country = 2;
    }

    oneof value {
        Email email = 1;
        Phone phone = 2;
    }
}

message Email {
    string address = 1;
}
"""

        assertTrue(nestedRendered == expectedNested)
      },
      test("AutoPrefixEnums flag adds type name as prefix to enum members") {
        enum Status derives Schema { case Active, Inactive, Pending }
        case class StatusMessage(status: Status) derives Schema

        val standardCodec   = Schema[StatusMessage].derive(deriver)
        val autoPrefixCodec = Schema[StatusMessage].derive(deriverWithAutoPrefixEnums)

        val standardRendered   = renderCodec(standardCodec)
        val autoPrefixRendered = renderCodec(autoPrefixCodec)

        val expectedStandard = """syntax = "proto3";

package test;

message StatusMessage {
    Status status = 1;
}

enum Status {
    ACTIVE = 0;
    INACTIVE = 1;
    PENDING = 2;
}
"""

        val expectedAutoPrefix = """syntax = "proto3";

package test;

message StatusMessage {
    Status status = 1;
}

enum Status {
    STATUS_ACTIVE = 0;
    STATUS_INACTIVE = 1;
    STATUS_PENDING = 2;
}
"""

        assertTrue(standardRendered == expectedStandard) &&
          assertTrue(autoPrefixRendered == expectedAutoPrefix)
      },
      test("AutoPrefixEnums handles complex type names correctly") {
        enum XMLParser derives Schema   { case Ready     }
        enum HTTPStatus derives Schema  { case Active    }
        enum HTML5Parser derives Schema { case Valid     }
        enum IOUtils derives Schema     { case Available }

        case class ComplexMessage(
          xml: XMLParser,
          http: HTTPStatus,
          html: HTML5Parser,
          io: IOUtils
        ) derives Schema

        val codec    = Schema[ComplexMessage].derive(deriverWithAutoPrefixEnums)
        val rendered = renderCodec(codec)

        val expected = """syntax = "proto3";

package test;

message ComplexMessage {
    XMLParser xml = 1;
    HTTPStatus http = 2;
    HTML5Parser html = 3;
    IOUtils io = 4;
}

enum XMLParser {
    XML_PARSER_READY = 0;
}

enum HTTPStatus {
    HTTP_STATUS_ACTIVE = 0;
}

enum HTML5Parser {
    HTML5_PARSER_VALID = 0;
}

enum IOUtils {
    IO_UTILS_AVAILABLE = 0;
}
"""

        assertTrue(rendered == expected)
      },
      test("enum members already in upper case are kept as is") {
        enum PlaybackOrder derives Schema { case LINEAR, SHUFFLE, SMART_SHUFFLE }
        case class Playback(order: PlaybackOrder) derives Schema

        val standardRendered   = renderCodec(Schema[Playback].derive(deriver))
        val autoPrefixRendered = renderCodec(Schema[Playback].derive(deriverWithAutoPrefixEnums))

        val expectedStandard = """syntax = "proto3";

package test;

message Playback {
    PlaybackOrder order = 1;
}

enum PlaybackOrder {
    LINEAR = 0;
    SHUFFLE = 1;
    SMART_SHUFFLE = 2;
}
"""

        val expectedAutoPrefix = """syntax = "proto3";

package test;

message Playback {
    PlaybackOrder order = 1;
}

enum PlaybackOrder {
    PLAYBACK_ORDER_LINEAR = 0;
    PLAYBACK_ORDER_SHUFFLE = 1;
    PLAYBACK_ORDER_SMART_SHUFFLE = 2;
}
"""

        assertTrue(standardRendered == expectedStandard) &&
          assertTrue(autoPrefixRendered == expectedAutoPrefix)
      },
      test("case object enum members already in upper case are kept as is") {
        sealed trait Result derives Schema
        object Result {
          case object OK    extends Result
          case object ERROR extends Result
        }
        case class Response(result: Result) derives Schema

        val rendered = renderCodec(Schema[Response].derive(deriver))
        val expected = """syntax = "proto3";

package test;

message Response {
    Result result = 1;
}

enum Result {
    OK = 0;
    ERROR = 1;
}
"""

        assertTrue(rendered == expected)
      },
      test("enum members with acronyms and digits are split at word boundaries") {
        enum Failure derives Schema { case HTTPError, TimedOutIO, Http2Reset, A1, Mixed_Case }
        case class FailureMessage(failure: Failure) derives Schema

        val rendered = renderCodec(Schema[FailureMessage].derive(deriver))
        val expected = """syntax = "proto3";

package test;

message FailureMessage {
    Failure failure = 1;
}

enum Failure {
    HTTP_ERROR = 0;
    TIMED_OUT_IO = 1;
    HTTP2_RESET = 2;
    A1 = 3;
    MIXED_CASE = 4;
}
"""

        assertTrue(rendered == expected)
      },
      test("proteus enum suffix modifier adds suffix to enum members") {
        enum Priority derives Schema { case Low, Medium, High }
        case class PriorityMessage(priority: Priority) derives Schema

        val codec    = Schema[PriorityMessage].derive(deriver.modifier[Priority](enumSuffix("_LEVEL")))
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message PriorityMessage {
    Priority priority = 1;
}

enum Priority {
    LOW__LEVEL = 0;
    MEDIUM__LEVEL = 1;
    HIGH__LEVEL = 2;
}
"""

        assertTrue(rendered == expected)
      },
      test("enumSuffix modifier works with AutoPrefixEnums flag") {
        enum Status derives Schema { case Active, Inactive, Pending }
        case class StatusMessage(status: Status) derives Schema

        val codecWithExplicitSuffix = Schema[StatusMessage].derive(
          deriverWithAutoPrefixEnums.modifier[Status](enumSuffix("_STATE"))
        )

        val rendered = renderCodec(codecWithExplicitSuffix)
        val expected = """syntax = "proto3";

package test;

message StatusMessage {
    Status status = 1;
}

enum Status {
    STATUS_ACTIVE__STATE = 0;
    STATUS_INACTIVE__STATE = 1;
    STATUS_PENDING__STATE = 2;
}
"""

        assertTrue(rendered == expected)
      },
      test("enumPrefix modifier takes priority over AutoPrefixEnums flag") {
        enum Status derives Schema { case Active, Inactive, Pending }
        case class StatusMessage(status: Status) derives Schema

        val codecWithExplicitPrefix = Schema[StatusMessage].derive(
          deriverWithAutoPrefixEnums.modifier[Status](enumPrefix("USER"))
        )

        val rendered = renderCodec(codecWithExplicitPrefix)
        val expected = """syntax = "proto3";

package test;

message StatusMessage {
    Status status = 1;
}

enum Status {
    USER_ACTIVE = 0;
    USER_INACTIVE = 1;
    USER_PENDING = 2;
}
"""

        assertTrue(rendered == expected)
      },
      test("enum prefix and suffix can be combined") {
        enum Status derives Schema { case Active, Inactive, Pending }
        case class StatusMessage(status: Status) derives Schema

        val codecWithBoth = Schema[StatusMessage].derive(
          deriver
            .modifier[Status](enumPrefix("USER"))
            .modifier[Status](enumSuffix("_FLAG"))
        )

        val rendered = renderCodec(codecWithBoth)
        val expected = """syntax = "proto3";

package test;

message StatusMessage {
    Status status = 1;
}

enum Status {
    USER_ACTIVE__FLAG = 0;
    USER_INACTIVE__FLAG = 1;
    USER_PENDING__FLAG = 2;
}
"""

        assertTrue(rendered == expected)
      }
    ),
    suite("Recursive Types")(
      test("recursive type renders correctly") {
        case class Recursive(a: Int, b: Option[Recursive]) derives Schema
        val codec    = Schema[Recursive].derive(deriver)
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message Recursive {
    int32 a = 1;
    optional Recursive b = 2;
}
"""

        assertTrue(rendered == expected)
      }
    ),
    suite("Field-Specific Instance Override")(
      test("field-specific instance renders custom type for overridden field") {
        case class TimestampWrapper(millis: Long) derives Schema

        val timestampCodec: ProtobufCodec[Long] =
          Schema[TimestampWrapper]
            .derive(deriver)
            .transform[Long](_.millis, TimestampWrapper(_))

        case class Event(id: Int, createdAt: Long) derives Schema

        val codec    = Schema[Event].derive(deriver.instance[Event, Long]("createdAt", timestampCodec))
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message Event {
    int32 id = 1;
    TimestampWrapper created_at = 2;
}

message TimestampWrapper {
    int64 millis = 1;
}
"""

        assertTrue(rendered == expected)
      },
      test("field-specific instance only affects specified field in rendering") {
        case class TimestampWrapper(millis: Long) derives Schema

        val timestampCodec: ProtobufCodec[Long] =
          Schema[TimestampWrapper]
            .derive(deriver)
            .transform[Long](_.millis, TimestampWrapper(_))

        case class Event(id: Int, createdAt: Long, updatedAt: Long) derives Schema

        val codec    = Schema[Event].derive(deriver.instance[Event, Long]("createdAt", timestampCodec))
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message Event {
    int32 id = 1;
    TimestampWrapper created_at = 2;
    int64 updated_at = 3;
}

message TimestampWrapper {
    int64 millis = 1;
}
"""

        assertTrue(rendered == expected)
      },
      test("multiple field-specific instances render correctly") {
        case class MillisWrapper(millis: Long) derives Schema
        case class SecondsWrapper(seconds: Long) derives Schema

        val millisCodec: ProtobufCodec[Long] =
          Schema[MillisWrapper].derive(deriver).transform[Long](_.millis, MillisWrapper(_))

        val secondsCodec: ProtobufCodec[Long] =
          Schema[SecondsWrapper].derive(deriver).transform[Long](_.seconds, SecondsWrapper(_))

        case class Event(id: Int, createdAt: Long, updatedAt: Long) derives Schema

        val codec    = Schema[Event].derive(
          deriver
            .instance[Event, Long]("createdAt", millisCodec)
            .instance[Event, Long]("updatedAt", secondsCodec)
        )
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message Event {
    int32 id = 1;
    MillisWrapper created_at = 2;
    SecondsWrapper updated_at = 3;
}

message MillisWrapper {
    int64 millis = 1;
}

message SecondsWrapper {
    int64 seconds = 1;
}
"""

        assertTrue(rendered == expected)
      },
      test("field-specific instance override with oneOf codec for optional field") {
        enum OptionalInt derives Schema {
          case NoInt
          case IntValue(int: Int)
        }

        object OptionalInt {
          given Schema[OptionalInt.NoInt.type] = Schema[Empty].transform[OptionalInt.NoInt.type](_ => OptionalInt.NoInt, _ => Empty())
          given Schema[OptionalInt.IntValue]   = Schema[Int].transform[OptionalInt.IntValue](OptionalInt.IntValue(_), _.int)
        }

        val optionalIntCodec: ProtobufCodec[Option[Int]] =
          Schema[OptionalInt]
            .derive(deriver)
            .transform[Option[Int]](
              {
                case OptionalInt.NoInt         => None
                case OptionalInt.IntValue(int) => Some(int)
              },
              {
                case None      => OptionalInt.NoInt
                case Some(int) => OptionalInt.IntValue(int)
              }
            )

        case class Test(a: Option[Int], b: Option[Int]) derives Schema

        val oneofOptionIntCodec = Schema[Option[Int]].derive(deriver.modifier[Option[Int]](oneOf))

        val testDeriver = deriver
          .instance[Option[Int]](optionalIntCodec)
          .instance[Test, Option[Int]]("a", oneofOptionIntCodec)

        val codec    = Schema[Test].derive(testDeriver)
        val rendered = renderCodec(codec)

        val expected = """syntax = "proto3";

package test;

message Test {
    oneof a {
        Empty no_a = 1;
        int32 a_value = 2;
    }
    OptionalInt b = 3;
}

message Empty {}

message OptionalInt {
    oneof value {
        Empty no_int = 1;
        int32 int_value = 2;
    }
}
"""

        assertTrue(rendered == expected)
      }
    ),
    suite("Options Rendering")(
      test("option value with a list of messages") {
        import ProtoIR.OptionVal.*

        case class MessageWithList(id: Int) derives Schema
        val items  = MessageList(List(MessageValue(List("a" -> IntLit(1))), MessageValue(List("a" -> IntLit(2)))))
        val option = ProtoIR.OptionValue(ProtoIR.OptionName.Extension("x"), MessageValue(List("k" -> items)))
        val codec  = Schema[MessageWithList].derive(deriver.customizeMessages(_.copy(options = List(option))))

        assertTrue(renderCodec(codec).contains("        k: [{ a: 1 }, { a: 2 }]\n"))
      },
      test("field with custom options renders bracket notation") {
        val field    = ProtoIR.Field(
          ProtoIR.Type.Int32,
          "seq",
          1,
          optional = false,
          comment = None,
          options = List(ProtoIR.OptionValue.boolLit(ProtoIR.OptionName.Extension("spec.nullable"), true))
        )
        val msg      = ProtoIR.Message("Test", List(ProtoIR.MessageElement.FieldElement(field)), List.empty)
        val cu       = CompilationUnit(Some("test"), List(Statement.TopLevelStatement(ProtoIR.TopLevelDef.MessageDef(msg))), List.empty)
        val rendered = Renderer.render(cu)
        val expected = """syntax = "proto3";

package test;

message Test {
    int32 seq = 1 [(spec.nullable) = true];
}
"""
        assertTrue(rendered == expected)
      },
      test("field with deprecated and custom options merges into single bracket block") {
        val field    = ProtoIR.Field(
          ProtoIR.Type.Int32,
          "seq",
          1,
          optional = false,
          comment = None,
          options = List(
            ProtoIR.OptionValue.deprecated,
            ProtoIR.OptionValue.boolLit(ProtoIR.OptionName.Extension("spec.nullable"), true)
          )
        )
        val msg      = ProtoIR.Message("Test", List(ProtoIR.MessageElement.FieldElement(field)), List.empty)
        val cu       = CompilationUnit(Some("test"), List(Statement.TopLevelStatement(ProtoIR.TopLevelDef.MessageDef(msg))), List.empty)
        val rendered = Renderer.render(cu)
        val expected = """syntax = "proto3";

package test;

message Test {
    int32 seq = 1 [deprecated = true, (spec.nullable) = true];
}
"""
        assertTrue(rendered == expected)
      },
      test("message with statement-level options") {
        val msg      = ProtoIR.Message(
          "PlayStart",
          List(
            ProtoIR.MessageElement.FieldElement(ProtoIR.Field(ProtoIR.Type.Int32, "food", 1, optional = false, comment = None))
          ),
          List.empty,
          comment = None,
          options = List(
            ProtoIR.OptionValue(
              ProtoIR.OptionName.Extension("spec.analytics"),
              ProtoIR.OptionVal.MessageValue(List("track" -> ProtoIR.OptionVal.MessageValue()))
            )
          )
        )
        val cu       = CompilationUnit(Some("test"), List(Statement.TopLevelStatement(ProtoIR.TopLevelDef.MessageDef(msg))), List.empty)
        val rendered = Renderer.render(cu)
        val expected = """syntax = "proto3";

package test;

message PlayStart {
    option (spec.analytics) = {
        track: {}
    };

    int32 food = 1;
}
"""
        assertTrue(rendered == expected)
      },
      test("enum with statement-level options") {
        val e        = ProtoIR.Enum(
          "CookieGrade",
          List(
            ProtoIR.EnumValue("COOKIE_GRADE_UNSPECIFIED", 0),
            ProtoIR.EnumValue("COOKIE_GRADE_S", 1, options = List(ProtoIR.OptionValue.stringLit(ProtoIR.OptionName.Extension("spec.value"), "S")))
          ),
          List.empty,
          comment = None,
          options = List(ProtoIR.OptionValue.identifier(ProtoIR.OptionName.Extension("spec.type"), "FIELD_TYPE_STRING"))
        )
        val cu       = CompilationUnit(Some("test"), List(Statement.TopLevelStatement(ProtoIR.TopLevelDef.EnumDef(e))), List.empty)
        val rendered = Renderer.render(cu)
        val expected = """syntax = "proto3";

package test;

enum CookieGrade {
    option (spec.type) = FIELD_TYPE_STRING;
    COOKIE_GRADE_UNSPECIFIED = 0;
    COOKIE_GRADE_S = 1 [(spec.value) = "S"];
}
"""
        assertTrue(rendered == expected)
      },
      test("enum value with inline options") {
        val e        = ProtoIR.Enum(
          "HappyResp",
          List(
            ProtoIR.EnumValue("HAPPY_RESP_UNSPECIFIED", 0),
            ProtoIR.EnumValue(
              "HAPPY_RESP_LOGGING",
              1,
              options = List(ProtoIR.OptionValue.stringLit(ProtoIR.OptionName.Extension("spec.value"), "logging"))
            )
          ),
          List.empty
        )
        val cu       = CompilationUnit(Some("test"), List(Statement.TopLevelStatement(ProtoIR.TopLevelDef.EnumDef(e))), List.empty)
        val rendered = Renderer.render(cu)
        val expected = """syntax = "proto3";

package test;

enum HappyResp {
    HAPPY_RESP_UNSPECIFIED = 0;
    HAPPY_RESP_LOGGING = 1 [(spec.value) = "logging"];
}
"""
        assertTrue(rendered == expected)
      },
      test("deprecated modifier marks field as deprecated") {
        case class DeprecatedTest(oldField: Int, newField: String) derives Schema
        val codec    = Schema[DeprecatedTest].derive(deriver.modifier[DeprecatedTest]("oldField", deprecated))
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message DeprecatedTest {
    int32 old_field = 1 [deprecated = true];
    string new_field = 2;
}
"""
        assertTrue(rendered == expected)
      },
      test("deprecated modifier marks enum value as deprecated") {
        enum Status derives Schema { case Active, Inactive, Pending }
        case class StatusMessage(status: Status) derives Schema
        val codec    = Schema[StatusMessage].derive(deriver.modifier[Status]("Inactive", deprecated))
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message StatusMessage {
    Status status = 1;
}

enum Status {
    ACTIVE = 0;
    INACTIVE = 1 [deprecated = true];
    PENDING = 2;
}
"""
        assertTrue(rendered == expected)
      },
      test("complex message with nested types, multiline options, field options, and enum options") {
        import ProtoIR.*

        enum CookieGrade derives Schema { case Unspecified, S, A, B, C }
        case class Cookie(seq: Option[Int], grade: CookieGrade, abc: Option[Long]) derives Schema
        case class PlayStart(cookieArray: List[Cookie]) derives Schema

        val specNullable = OptionName.Extension("spec.nullable")
        val specValue    = OptionName.Extension("spec.value")

        val customDeriver = deriver
          .enable(ProtobufDeriver.DerivationFlag.AutoPrefixEnums)
          .modifier[Cookie](nested)
          .modifier[Cookie]("seq", deprecated)
          .modifier[Cookie]("grade", comment("comment"))
          .customizeEnums { e =>
            val prefix = proteus.internal.toUpperSnakeCase(e.name) + "_"
            e.copy(
              options = e.options :+ OptionValue.identifier(OptionName.Extension("spec.type"), "FIELD_TYPE_STRING"),
              values = e.values.map(v => v.copy(options = v.options :+ OptionValue.stringLit(specValue, v.name.stripPrefix(prefix))))
            )
          }
          .customizeMessages { msg =>
            val withAnalytics =
              if (msg.nested) msg
              else
                msg.copy(
                  options = msg.options :+ OptionValue(
                    OptionName.Extension("spec.analytics"),
                    OptionVal.MessageValue(List("track" -> OptionVal.MessageValue()))
                  )
                )
            val withNullable  = withAnalytics.copy(elements = withAnalytics.elements.map {
              case f @ MessageElement.FieldElement(field) if field.optional =>
                MessageElement.FieldElement(field.copy(optional = false, options = field.options :+ OptionValue.boolLit(specNullable, true)))
              case other                                                    => other
            })
            withNullable
          }

        val codec    = Schema[PlayStart].derive(customDeriver)
        val rendered = renderCodec(codec)
        val expected = """syntax = "proto3";

package test;

message PlayStart {
    option (spec.analytics) = {
        track: {}
    };

    message Cookie {
        int32 seq = 1 [deprecated = true, (spec.nullable) = true];
        CookieGrade grade = 2; // comment
        int64 abc = 3 [(spec.nullable) = true];
    }

    repeated Cookie cookie_array = 1;
}

enum CookieGrade {
    option (spec.type) = FIELD_TYPE_STRING;
    COOKIE_GRADE_UNSPECIFIED = 0 [(spec.value) = "UNSPECIFIED"];
    COOKIE_GRADE_S = 1 [(spec.value) = "S"];
    COOKIE_GRADE_A = 2 [(spec.value) = "A"];
    COOKIE_GRADE_B = 3 [(spec.value) = "B"];
    COOKIE_GRADE_C = 4 [(spec.value) = "C"];
}
"""
        assertTrue(rendered == expected)
      }
    )
  )
}

module gir.return_value;

import gir.param;
import gir.type_node;
import std_includes;
import utils;

/// Function return value
final class ReturnValue : TypeNode
{
  this(Base parent, XmlNode node)
  {
    super(parent);
    fromXml(node);
  }

  override @property dstring name()
  {
    return "[RETURN]";
  }

  override void fromXml(XmlNode node)
  {
    super.fromXml(node);

    ownership = cast(Ownership)OwnershipValues.countUntil(node.get("transfer-ownership"));
    nullable = node.get("nullable") == "1";
    borrowAttr = node.get("gid-borrow"); // Custom gid attribute set by def rule (see borrowAttr)
    viewAttr = node.get("gid-view"); // Custom gid attribute set by def rule (see ViewMode)
  }

  protected override void resolve()
  {
    super.resolve;

    // Return pointers to basic types which aren't arrays should be treated as pointers
    // Return value pointers to basic types need special handling. When a function returns
    // a pointer to a basic type (e.g., int*, guint*), it's typically returning a reference
    // to data, not a single value. We reclassify these as Pointer kind to generate correct
    // D bindings. A more generic solution would be to handle this at the TypeNode level,
    // but that requires broader refactoring of the type resolution system.
    with(TypeKind) if (containerType == ContainerType.None && cType.countStars > 0
      && kind.among(Basic, BasicAlias, Enum, Flags))
    {
      info("Changing " ~ fullDName.to!string ~ " with C type " ~ cType.to!string ~ " from " ~ kind.to!string ~ " to pointer");
      kind = TypeKind.Pointer;

      if (cType.startsWith("const"))
        _dType = "const("d ~ _dType.stripConstPtr ~ ")"d ~ (cast(dchar)'*').repeat(cType.countStars).to!dstring;
      else
        _dType = _dType.stripConstPtr ~ (cast(dchar)'*').repeat(cType.countStars).to!dstring;
    }
  }

  override void toJson(ref JSONValue js)
  {
    super.toJson(js);
    js.jsonSetNonDefault("nullable", nullable);
  }

  bool nullable; /// Pointer can be null
  Param lengthParam; /// If this is an array return value, this can be set to an array length parameter
  Param[] lengthArrayParams; /// Array parameters which use return value as length

  /// Custom "gid-borrow" attribute (definitions) of a transfer none borrowed structure (see Structure.borrowed) return
  /// value of a function: the name of the In parameter which owns it or "static" for static/long-lived data (no owner)
  dstring borrowAttr;
  /// Custom "gid-view" attribute (definitions): "0", "1"/"readonly", "writable", or "direct" (see ViewMode)
  dstring viewAttr;
}

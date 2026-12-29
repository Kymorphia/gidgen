module gir.func;

import std.conv : to;
import std.range : zip;

import code_writer;
import defs;
import gir.alias_;
import gir.enumeration;
import gir.field;
import gir.param;
import gir.property;
import gir.repo;
import gir.return_value;
import gir.structure;
import gir.type_node;
import utils;

/**
 * Function like object. Can be a function, method, signal, callback, etc.
 */
final class Func : TypeNode
{
  this(Base parent, XmlNode node)
  {
    super(parent);
    fromXml(node);
  }

  override @property dstring name()
  {
    return _name;
  }

  override @property void name(dstring val)
  {
    _name = val;
  }

  /**
   * Get the function name formatted in D camelCase
   * Params:
   *   firstUpper = true to make first character uppercase also (defaults to false)
   */
  override dstring dName()
  {
    if (funcType == FuncType.VirtualMethod) // Virtual methods use a "vfunc" prefix to not clash with their invoker
      return repo.defs.symbolName("vfunc" ~ (vfuncQualified ? (cast(Structure)parent).dType : ""d)
        ~ _name.camelCase(true));

    return repo.defs.symbolName(_name.camelCase);
  }

  /// Override to handle functions which are namespaced inside of an Enumeration
  override dstring fullDName()
  {
    if (auto en = cast(Enumeration)parent)
      return en.fullNamespaceStruct ~ "." ~ dName;
    else
      return super.fullDName;
  }

  /**
   * Get the function name formatted in TitleCase
   */
  dstring titleName()
  {
    return repo.defs.symbolName(_name.camelCase(true));
  }

  /// Returns true if function has an instance parameter
  bool hasInstanceParam()
  {
    return params.length > 0 && params[0].isInstanceParam;
  }

  /**
   * Get a signal delegate instance parameter name. This is the dType of the parent class with a lowercase first letter.
   * Returns: Signal delegate instance parameter name or null if parent is not a class
   */
  dstring signalDelegInstanceParam()
  {
    if (auto owningClass = cast(Structure)parent)
      if (owningClass != repo.globalStruct)
        return repo.defs.symbolName(owningClass.dType[0].toLower ~ owningClass.dType[1 .. $]);

    return null;
  }

  /**
   * Check if a function is static (not a method, constructor, and not in global module)
   * Returns: true if the function is static, false otherwise
   */
  bool isStatic()
  {
    return !funcType.among(FuncType.Method, FuncType.VirtualMethod) && !isCtor && parent !is repo.globalStruct;
  }

  /// Returns true if the callback has closure data (closure parameter or closure field)
  @property bool hasClosure()
  {
    return closureParam || !closureField.empty;
  }

  /**
   * Get a D expression for accessing the closure data from within a C callback trampoline.
   * Returns: D code expression or null if the callback has no closure
   */
  dstring closureExpr()
  {
    if (closureParam)
      return closureParam.dName;

    if (closureFieldParam)
      return "(cast(" ~ closureFieldParam.cType ~ ")" ~ closureFieldParam.dName ~ ")." ~ closureFieldName;

    return null;
  }

  override void fromXml(XmlNode node)
  {
    super.fromXml(node);

    _name = origName = node.get("name");
    funcType = cast(FuncType)FuncTypeValues.countUntil(node.id);
    cName = node.get("c:identifier");

    if (cName.empty)
      cName = node.get("c:type");

    version_ = node.get("version");
    shadowedBy = node.get("shadowed-by");
    shadows = node.get("shadows");
    invoker = node.get("invoker");
    movedTo = node.get("moved-to");
    introspectable = node.get("introspectable", "1") == "1";
    throws = node.get("throws") == "1";
    action = node.get("action") == "1";
    detailed = node.get("detailed") == "1";
    noHooks = node.get("noHooks") == "1";
    noRecurse = node.get("noRecurse") == "1";
    deprecated_ = node.get("deprecated") == "1";
    deprecatedVersion = node.get("deprecated-version");
    when = cast(SignalWhen)SignalWhenValues.countUntil(node.get("when"));
    closureField = node.get("gid-closure-field"); // Custom gid attribute set by def rule: "<paramName>.<fieldName>"
    unmapFunc = node.get("gid-unmap"); // Custom gid attribute set by def rule: C unmap function of a map function
    mapSourceName = node.get("gid-map-source"); // Custom gid attribute set by def rule: mapped source parameter
  }

  /**
   * Get the mapped structure parameter of a map function (see unmapFunc).
   * Returns: The Out caller allocated Wrap structure parameter, null if none
   */
  Param mapParam()
  {
    auto found = params.find!(p => p.direction == ParamDirection.Out && p.callerAllocates
      && p.kind == TypeKind.Wrap);
    return found.empty ? null : found.front;
  }

  /**
   * Get the mapped source parameter of a map function (see mapSourceName).
   * Returns: The In object or structure parameter named by mapSourceName, null if not set or not found
   */
  Param mapSource()
  {
    auto found = params.find!(p => p.name == mapSourceName && p.direction == ParamDirection.In
      && p.kind.among(TypeKind.Opaque, TypeKind.Wrap, TypeKind.Boxed, TypeKind.Reffed, TypeKind.Object));
    return found.empty ? null : found.front;
  }

  /**
   * Get the class which has the MapScope alias of a map function (see unmapFunc): the class of the function, or the
   * class of the mapped structure for global functions.
   */
  Structure mapScopeClass()
  {
    auto st = cast(Structure)parent;
    return st && st.kind != TypeKind.Namespace ? st : cast(Structure)mapParam.typeObject;
  }

  /// Get the gid.core.wrap.MapScope template instance type of a map function (see unmapFunc)
  dstring mapScopeTemplate()
  {
    auto source = mapSource;
    return "gid.core.wrap.MapScope!(" ~ mapParam.fullDType ~ ", " ~ unmapFunc ~ ", "
      ~ (source ? source.fullDType : (cast(Structure)parent).fullDType) ~ ")";
  }

  /**
   * Get the MapScope alias name of a map function in its mapScopeClass: "MapScope" if all the map functions of the
   * class use the same MapScope type, otherwise "<FuncName>Scope".
   */
  dstring mapScopeName()
  {
    auto distinct = mapScopeClass.mapScopeFuncs.map!(f => f.mapScopeTemplate).array.sort.uniq.count;
    return distinct == 1 ? "MapScope"d : dName.camelCase(true) ~ "Scope";
  }

  /**
   * Get the parameter which owns a borrowed structure return value (see ReturnValue.borrowAttr).
   * Returns: The In object or structure parameter named by the return value "gid-borrow" attribute, null if none
   */
  Param returnBorrowOwner()
  {
    auto found = params.find!(p => p.name == returnVal.borrowAttr && p.direction == ParamDirection.In
      && p.kind.among(TypeKind.Opaque, TypeKind.Wrap, TypeKind.Boxed, TypeKind.Reffed, TypeKind.Object));
    return found.empty ? null : found.front;
  }

  /**
   * Get the parameter which owns a borrowed InOut Wrap** callback parameter (see Param.borrowAttr).
   * Returns: The In object or structure parameter named by the parameter "gid-borrow" attribute, null if none
   */
  Param paramBorrowOwner(Param pa)
  {
    if (pa.borrowAttr.length == 0)
      return null;

    auto found = params.find!(p => p.name == pa.borrowAttr && p.direction == ParamDirection.In
      && p.kind.among(TypeKind.Opaque, TypeKind.Wrap, TypeKind.Boxed, TypeKind.Reffed, TypeKind.Object));
    return found.empty ? null : found.front;
  }

  /// Returns true if any callback parameter borrows from this In parameter (see Param.borrowAttr)
  bool isParamBorrowOwner(Param pa)
  {
    return params.canFind!(p => p.borrowAttr == pa.name && p.isBorrowedInOut);
  }

  /// D method name for a companion DataView method (e.g. "getDataView" or "getPixelsView")
  @property dstring viewMethodName()
  {
    return (shadowsFunc ? shadowsFunc.dName : dName) ~ "View";
  }

  /// Effective data view mode for this function's return value
  @property ViewMode effectiveReturnViewMode()
  {
    if (!returnVal || returnVal.active != Active.Enabled)
      return ViewMode.None;

    auto mode = parseViewAttr(returnVal.viewAttr);
    if (mode != ViewMode.Unset)
      return mode;

    auto st = cast(Structure)parent;
    if (!st)
      return ViewMode.None;

    auto stMode = st.effectiveViewMode;
    if (stMode == ViewMode.None || returnVal.ownership != Ownership.None || !isViewCompatibleArray(returnVal))
      return ViewMode.None;

    if (stMode.among(ViewMode.ReadOnly, ViewMode.Writable)
        && (!funcType.among(FuncType.Method, FuncType.VirtualMethod) || st.kind == TypeKind.Struct
            || st.hasMemberName(viewMethodName)))
      return ViewMode.None;

    return stMode;
  }

  /// Returns true if this function generates a companion "...View" DataView method
  @property bool hasViewCompanion()
  {
    return effectiveReturnViewMode.among(ViewMode.ReadOnly, ViewMode.Writable) != 0;
  }

  /// Generate adrdox documentation for the companion "...View" DataView method
  dstring genViewDocs()
  {
    auto baseName = shadowsFunc ? shadowsFunc.dName : dName;
    auto mode = effectiveReturnViewMode;
    auto accessDesc = mode == ViewMode.Writable ? "writable"d : "read-only"d;

    auto s = "/**\n    Borrowed "d ~ accessDesc ~ " [gid.core.wrap.DataView] version of [" ~ baseName
      ~ "] without copying the underlying data.\n"
      ~ "    Keeps this object alive while the view exists.\n";

    auto paramDescrs = params.filter!(pa => !(pa.isInstanceParam || pa.isArrayLength || pa.isClosure || pa.isDestroy))
      .map!(pa => "      " ~ pa.dName ~ " = " ~ gdocToDDocFunc(pa.docContent, "        ").stripLeft).array;

    if (!paramDescrs.empty)
    {
      s ~= "\n    Params:\n"d;
      s ~= paramDescrs.join("\n") ~ "\n";
    }

    if (returnVal && returnVal.docContent.length > 0)
      s ~= "    Returns: " ~ gdocToDDocFunc(returnVal.docContent, "      ").stripLeft ~ "\n";

    if (throws)
      s ~= "    Throws: [" ~ errorDomain ~ "]\n";

    s ~= "*/";
    return s;
  }

  override dstring genDocs()
  {
    if (docContent.length == 0)
      return "/** */"; // Add blank docs if none, so that it is still included in generated DDocs

    auto s = "/**\n    "d ~ gdocToDDocFunc(docContent, "    ").stripLeft ~ "\n";

    auto paramDescrs = params.filter!(pa => !(pa.isInstanceParam || pa.isArrayLength || pa.isClosure || pa.isDestroy))
      .map!(pa => "      " ~ pa.dName ~ " = " ~ gdocToDDocFunc(pa.docContent, "        ").stripLeft
        ~ pa.borrowedArgDoc
        ~ (pa.isBorrowedInOut ? Param.borrowedInOutDoc : "")
        ~ (pa.isInPlaceBoxedArg ? Param.inPlaceBoxedArgDoc : "")
        ~ (unmapFunc.length > 0 && pa is mapParam ? " (mapped structure scope, unmapped by its `unmap()` or when it goes"
        ~ " out of scope, use a local variable: `" ~ mapScopeClass.dType ~ "." ~ mapScopeName ~ " " ~ pa.dName ~ ";`)"d
        : "")).array;

    if (!paramDescrs.empty)
    {
      s ~= "\n    Params:\n"d;
      s ~= paramDescrs.join("\n") ~ "\n";
    }

    if (returnVal && returnVal.origDType != "none" && returnVal.active == Active.Enabled
        && returnVal.lengthArrayParams.length == 0)
      s ~= "    Returns: " ~ gdocToDDocFunc(returnVal.docContent, "      ").stripLeft ~ "\n";

    if (throws)
      s ~= "    Throws: [" ~ errorDomain ~ "]\n";

    if (funcType == FuncType.VirtualMethod && (cast(Structure)parent).kind == TypeKind.Interface)
    {
      s ~= "\n    Interface virtual method: calls the C implementation of the interface of the object's class (or of the\n"
        ~ "    nearest C ancestor class of a D subclass type, a no-op if it does not implement the interface), use `super."
        ~ dName ~ "`\n    to chain up from an override.\n";

      if (noTrampolineReason.empty)
        s ~= "    Overrides are installed in the interface structure of the D subclass GType (see `gid.gobject2.object.DigSubclass`).\n";
      else
        s ~= "    Overriding it from D is not supported (" ~ noTrampolineReason.to!dstring ~ ").\n";
    }
    else if (funcType == FuncType.VirtualMethod)
    {
      s ~= "\n    Virtual method: calls the C implementation of the object's class (or of the nearest C ancestor class of a\n"
        ~ "    D subclass type), use `super." ~ dName ~ "` to chain up from an override.\n";

      if (noTrampolineReason.empty)
        s ~= "    Overrides are installed in the class structure of the D subclass GType (see `gid.gobject2.object.DigSubclass`).\n";
      else
        s ~= "    Overriding it from D is not supported (" ~ noTrampolineReason.to!dstring ~ ").\n";
    }

    if (!docVersion.empty || !docDeprecated.empty)
    {
      s ~= "\n";

      if (!docVersion.empty)
        s ~= "    Version: " ~ docVersion ~ "\n";

      if (!docDeprecated.empty)
        s ~= "    Deprecated: " ~ gdocToDDocFunc(docDeprecated, "      ").stripLeft ~ "\n";
    }

    return s ~ "*/";
  }

  /**
  * Format a GTK doc string to be a DDoc string.
  * Newlines are formatted with a prefix to match the indentation for the comment block.
  * Parameter references are converted to D names and set to bold.
  * Function references func() are changed to the D function/method name and set to bold.
  *
  * Params:
  *   gdoc = The GTK doc string
  *   prefix = The newline wrap prefix
  * Returns: The DDoc formatted string
  */
  dstring gdocToDDocFunc(dstring gdoc, dstring prefix = "    ")
  {
    auto paramRe = ctRegex!(r"@(\w)"d);

    gdoc = repo.gdocToDDoc(gdoc, prefix);

    dstring paramReplaceFunc(Captures!(dstring) m)
    {
      foreach (pa; params)
        if (pa.name == m[1])
          return "`" ~ pa.dName ~ "`";

      return m[1];
    }

    return gdoc.replaceAll!(paramReplaceFunc)(paramRe); // Replace @cName with `dName` for parameters
  }

  protected override void fixup()
  {
    if (!cast(Field)parent)
    {
      _name = repo.subTypeStr(origName);

      if (funcType == FuncType.Callback && _name == origName)
        _name = _name.normalizeDTypeName();
    }

    super.fixup;

    if (!introspectable || !movedTo.empty || funcType == FuncType.FuncMacro || !shadowedBy.empty)
      active = Active.Ignored;

    if (returnVal)
    {
      if (returnVal.arrayLengthIndex >= 0) // Return array has a length argument?
      {
        if (hasInstanceParam) // Array length parameter indexes don't count instance parameters
          returnVal.arrayLengthIndex++;

        if (returnVal.arrayLengthIndex < params.length)
        {
          returnVal.lengthParam = params[returnVal.arrayLengthIndex];
          returnVal.lengthParam.isLengthReturnArray = true;
        }
      }

      returnVal.doFixup; // Fixup return value

      if (funcType == FuncType.Constructor) // Return actual instance type for constructors, not a GTK convenience type (like GtkWidget)
      {
        auto retSt = cast(Structure)returnVal.typeObject;
        auto parentSt = getParentByType!Structure;

        if (!(retSt is parentSt || returnVal.dType == parentSt.dType))
        {
          info("Changing return value for " ~ fullDName.to!string ~ " from type " ~ returnVal.dType.to!string
            ~ " to " ~ parentSt.dType.to!string);

          returnVal.dType = parentSt.dType;
          returnVal.typeObject = parentSt;
          returnVal.typeRepo = parentSt.typeRepo;
        }
      }
    }

    foreach (pa; params) // Fixup parameters
    {
      pa.doFixup;

      if (pa.isClosure && funcType == FuncType.Callback)
        closureParam = pa;
    }

    if (funcType == FuncType.Callback && !closureParam && closureField.empty)
    { // Search for closure parameter if it is not explicitly designated
      foreach (pa; params.retro) // Look in reverse, since it is more likely to be an end parameter
      {
        if (pa.dType == "void*" && pa.name.toLower.canFind("data"))
        {
          pa.isClosure = true;
          closureParam = pa;
          info("Designating parameter '" ~ pa.fullDName.to!string ~ "' as closure");
        }
      }
    }
  }

  protected override void resolve()
  {
    super.resolve;

    if (returnVal)
      returnVal.doResolve; // Resolve return value

    foreach (pa; params) // Resolve parameters
      pa.doResolve;
  }

  protected override void verify()
  {
    if (active != Active.Enabled)
      return;

    void disableFunc(string file, size_t line, string msg, TypeNode errorNode = null)
    {
      if (active == Active.Unsupported) // Only warn about the first reason a function is disabled
        return;

      active = Active.Unsupported;

      if (funcType == FuncType.VirtualMethod)
      { // Virtual methods are skipped without a warning, their invoker method is the primary API
        vfuncSkipReason = "unsupported marshalling";
        infoWithLoc(file, line, xmlLocation, "Skipping virtual method '" ~ fullDName.to!string ~ "': " ~ msg);
        return;
      }

      warnWithLoc(file, line, xmlLocation, "Disabling " ~ (funcType == FuncType.Signal ? "signal '" : "function '" )
        ~ fullDName.to!string ~ "': " ~ msg);
      TypeNode.dumpSelectorOnWarning(errorNode ? errorNode : this);
    }

    // Disable a callback, or mark a virtual method as not overridable from D (no C trampoline, see DelegWriter), for
    // C to D marshalling which is not supported
    void disableCallback(string file, size_t line, string msg, TypeNode errorNode = null)
    {
      if (funcType != FuncType.VirtualMethod)
      {
        disableFunc(file, line, msg, errorNode);
        return;
      }

      if (noTrampolineReason.empty)
      {
        noTrampolineReason = msg;
        infoWithLoc(file, line, xmlLocation, "No trampoline for virtual method '" ~ fullDName.to!string ~ "': " ~ msg);
      }
    }

    if (funcType == FuncType.VirtualMethod && !verifyVirtualMethod)
      return;

    if (!closureField.empty)
    {
      if (funcType != FuncType.Callback)
      {
        disableFunc(__FILE__, __LINE__, "'gid-closure-field' attribute is only valid on callback types");
        return;
      }

      if (closureParam)
      {
        disableFunc(__FILE__, __LINE__, "callback has both a closure parameter '" ~ closureParam.name.to!string
          ~ "' and a 'gid-closure-field' attribute");
        return;
      }

      auto parts = closureField.findSplit(".");
      if (parts[0].empty || parts[2].empty || parts[2].canFind('.'))
      {
        disableFunc(__FILE__, __LINE__, "invalid 'gid-closure-field' value '" ~ closureField.to!string
          ~ "', expected '<paramName>.<fieldName>'");
        return;
      }

      auto paIndex = params.countUntil!(x => x.name == parts[0]);
      if (paIndex < 0)
      {
        disableFunc(__FILE__, __LINE__, "'gid-closure-field' parameter '" ~ parts[0].to!string ~ "' not found");
        return;
      }

      auto pa = params[paIndex];
      auto st = cast(Structure)pa.typeObjectRoot;
      if (!st || pa.cType.countStars != 1 || pa.direction != ParamDirection.In)
      {
        disableFunc(__FILE__, __LINE__, "'gid-closure-field' parameter '" ~ parts[0].to!string
          ~ "' must be an input pointer to a structure or class", pa);
        return;
      }

      if (!st.fields.canFind!(x => x.name == parts[2]))
      {
        disableFunc(__FILE__, __LINE__, "'gid-closure-field' field '" ~ parts[2].to!string ~ "' not found in '"
          ~ st.fullDName.to!string ~ "'", pa);
        return;
      }

      closureFieldParam = pa;
      closureFieldName = parts[2];
    }

    if (!shadows.empty && !shadowsFunc)
    {
      disableFunc(__FILE__, __LINE__, "Could not resolve shadows function name " ~ shadows.to!string);
      return;
    }

    if (returnVal)
    {
      try
        returnVal.doVerify; // Verify the return type
      catch (Exception e)
      {
        disableFunc(e.file, e.line, "Return type error: " ~ e.msg, returnVal);
        return;
      }

      if (unmapFunc.length > 0)
      {
        if (!mapParam || returnVal.dType != "bool")
          disableFunc(__FILE__, __LINE__, "'gid-unmap' map function requires a boolean return value and an Out"
            ~ " caller allocated structure parameter", returnVal);
        else if (mapSourceName.length > 0 ? !mapSource : funcType != FuncType.Method)
          disableFunc(__FILE__, __LINE__, "'gid-unmap' map function source must be the instance or an In object or"
            ~ " structure parameter named by 'gid-map-source'", returnVal);
      }

      if (returnVal.borrowAttr.length > 0)
      {
        auto st = cast(Structure)returnVal.typeObject;

        if (!st || !st.borrowed || returnVal.ownership != Ownership.None)
          disableFunc(__FILE__, __LINE__, "'gid-borrow' return value requires a borrowed structure type without"
            ~ " ownership transfer", returnVal);
        else if (returnVal.borrowAttr != "static" && !returnBorrowOwner)
          disableFunc(__FILE__, __LINE__, "'gid-borrow' return value owner '" ~ returnVal.borrowAttr.to!string
            ~ "' is not an In object or structure parameter", returnVal);
      }

      if (returnVal.viewAttr.length > 0)
      {
        ViewMode mode;
        try
          mode = parseViewAttr(returnVal.viewAttr);
        catch (Exception e)
        {
          disableFunc(e.file, e.line, e.msg, returnVal);
          return;
        }

        if (mode.among(ViewMode.ReadOnly, ViewMode.Writable, ViewMode.Direct))
        {
          if (returnVal.ownership != Ownership.None || !isViewCompatibleArray(returnVal))
            disableFunc(__FILE__, __LINE__, "'gid-view' return value requires a transfer-ownership='none' dynamic array"
              ~ " with a compatible element type", returnVal);
          else if (mode.among(ViewMode.ReadOnly, ViewMode.Writable))
          {
            auto st = cast(Structure)parent;
            if (!funcType.among(FuncType.Method, FuncType.VirtualMethod) || !st || st.kind == TypeKind.Struct)
              disableFunc(__FILE__, __LINE__, "'gid-view' companion view requires an instance method on a class wrapper",
                returnVal);
            else if (st.hasMemberName(viewMethodName))
              disableFunc(__FILE__, __LINE__, "'gid-view' companion method '" ~ viewMethodName.to!string
                ~ "' collides with existing member", returnVal);
          }
        }
      }
    }

    if (funcType == FuncType.Signal)
    {
      if (returnVal.containerType != ContainerType.None)
      {
        disableFunc(__FILE__, __LINE__, "signal container return type '" ~ returnVal.containerType.to!string
          ~ "' not supported", returnVal);
        return;
      }

      with(TypeKind) if (returnVal.kind.among(StructAlias, Struct, Pointer, Callback, Opaque, Unknown, Namespace))
      {
        disableFunc(__FILE__, __LINE__, "signal return type '" ~ returnVal.kind.to!string ~ "' is not supported", returnVal);
        return;
      }
    }
    else if (funcType.among(FuncType.Callback, FuncType.VirtualMethod))
    {
      if (returnVal)
      {
        with (TypeKind) if (returnVal.containerType == ContainerType.None
            && returnVal.kind.among(Callback, Unknown, Container, Namespace))
          disableCallback(__FILE__, __LINE__, "callback return type '" ~ returnVal.kind.to!string
            ~ "' is not supported", returnVal);
        else if (returnVal.containerType != ContainerType.None)
        {
          if (returnVal.ownership != Ownership.Full)
          {
            disableCallback(__FILE__, __LINE__, "callback return container type '" ~ returnVal.containerType.to!string
              ~ "' ownership '" ~ returnVal.ownership.to!string ~ "' is not supported");
            if (active != Active.Enabled)
              return;
          }
        }
        else if (returnVal.kind == TypeKind.String && returnVal.ownership == Ownership.None)
        {
          disableCallback(__FILE__, __LINE__, "callback string return value with transfer none is not supported", returnVal);
          if (active != Active.Enabled)
            return;
        }
        else if (returnVal.cType.countStars > 0 && (returnVal.kind == TypeKind.StructAlias
            || (returnVal.kind.among(TypeKind.Struct, TypeKind.Wrap) && returnVal.ownership != Ownership.Full)))
        { // No D owner can keep a returned structure (Wrap structures are D GC memory) alive for C, only full transfer. Struct and Wrap values can be copied
          disableCallback(__FILE__, __LINE__, "callback structure pointer return value with ownership '"
            ~ returnVal.ownership.to!string ~ "' is not supported", returnVal);
          if (active != Active.Enabled)
            return;
        }
      }
    }

    if (returnVal)
    {
      if (returnVal.arrayLengthIndex >= 0)
      {
        if (!returnVal.lengthParam) // Return array has invalid length argument?
        {
          disableCallback(__FILE__, __LINE__, "invalid return array length parameter index", returnVal);
          if (active != Active.Enabled)
            return;
        }

        if (returnVal.lengthParam.direction != ParamDirection.Out)
        {
          disableCallback(__FILE__, __LINE__, "return array length parameter direction must be Out", returnVal.lengthParam);
          if (active != Active.Enabled)
            return;
        }
      }

      // Arrays of inline structures (not pointers) with full transfer can't be freed generically:
      // the element free function frees the instance pointer too, and there is no way to clear
      // just the element contents before freeing the array.
      with (TypeKind) if (returnVal.containerType == ContainerType.Array
        && returnVal.ownership == Ownership.Full && returnVal.arrayPtrDepth == 1
        && returnVal.elemTypes.length == 1 && returnVal.elemTypes[0].kind.among(Opaque, Boxed, Reffed))
      {
        disableCallback(__FILE__, __LINE__, "return array of inline '" ~ returnVal.elemTypes[0].kind.to!string
          ~ "' structures with full ownership is not supported", returnVal);
        return;
      }

      with (TypeKind) if (returnVal.containerType == ContainerType.Array && returnVal.ownership != Ownership.None
        && returnVal.arrayPtrDepth == 1 && returnVal.elemTypes[0].kind == Opaque)
        disableCallback(__FILE__, __LINE__, "return array of inline Opaque structures with ownership transfer is not supported", returnVal);
    }

    foreach (pi, pa; params)
    {
      if (pa.isInstanceParam && pi != 0)
        disableFunc(__FILE__, __LINE__, "invalid additional instance param '" ~ pa.name.to!string ~ "'", pa);

      if (pa.isClosure && pa != closureParam && funcType == FuncType.Callback)
        disableFunc(__FILE__, __LINE__, "multiple closure parameters", pa);

      try
        pa.doVerify; // Verify parameter
      catch (Exception e)
        disableFunc(e.file, e.line, "Parameter '" ~ pa.name.to!string ~ "' error: " ~ e.msg, pa);

      if (pa.containerType != ContainerType.None && pa.containerType != ContainerType.Array
          && pa.direction == ParamDirection.In && pa.ownership == Ownership.Container
          && funcType != FuncType.Callback && funcType != FuncType.Signal)
        disableFunc(__FILE__, __LINE__, "input container parameter '" ~ pa.name.to!string
          ~ "' with transfer container is not supported", pa);

      // Out/InOut arrays of inline structures with full transfer can't be freed generically (see return array check)
      with (TypeKind) if (pa.containerType == ContainerType.Array && pa.direction != ParamDirection.In
          && pa.ownership == Ownership.Full && pa.elemTypes.length == 1 && pa.elemTypes[0].kind.among(Opaque, Boxed, Reffed)
          && pa.arrayPtrDepth == (pa.callerAllocates ? 1 : 2))
        disableFunc(__FILE__, __LINE__, "output array parameter '" ~ pa.name.to!string ~ "' of inline '"
          ~ pa.elemTypes[0].kind.to!string ~ "' structures with full ownership is not supported", pa);

      if (!pa.resolved)
        disableFunc(__FILE__, __LINE__, "Unresolved parameter '" ~ pa.name.to!string ~ "' of type '" ~ pa.dType.to!string ~ "'", pa);

      with (TypeKind) if (funcType.among(FuncType.Callback, FuncType.VirtualMethod))
      {
        // Kinds which the delegate C callback marshalling does not support (virtual method parameters only, other
        // functions disable them in Param.verify)
        if (funcType == FuncType.VirtualMethod && !pa.isInstanceParam && ((pa.containerType == ContainerType.None
            && pa.kind.among(Callback, Unknown, Container, Namespace)) || (pa.containerType != ContainerType.None
            && pa.elemTypes.canFind!(x => x.kind.among(Callback, Unknown, Container, Namespace)))))
          disableCallback(__FILE__, __LINE__, "parameter '" ~ pa.name.to!string ~ "' of kind '" ~ pa.kind.to!string
            ~ "' is not supported", pa);

        // InOut instance pointer: full transfer returns a new reference/copy to C, or transfer-none Wrap**
        // borrowed from another parameter (gid-borrow) which may only be cleared (not replaced)
        if (pa.direction == ParamDirection.InOut && pa.kind.among(Opaque, Wrap, Boxed, Reffed, Object, Interface))
        {
          if (pa.kind == Wrap && pa.ownership == Ownership.None && pa.cType.countStars == 2 && pa.borrowAttr.length > 0)
          {
            if (!paramBorrowOwner(pa))
              disableCallback(__FILE__, __LINE__, "InOut param '" ~ pa.name.to!string ~ "' gid-borrow owner '"
                ~ pa.borrowAttr.to!string ~ "' not found (requires an In Opaque/Wrap/Boxed/Reffed/Object parameter)", pa);
          }
          else if (pa.cType.countStars != 2 || pa.ownership != Ownership.Full)
            disableCallback(__FILE__, __LINE__, "InOut param '" ~ pa.name.to!string ~ "' of type '" ~ pa.dType.to!string
              ~ "' in callback with C type '" ~ pa.cType.to!string ~ "' and ownership '" ~ pa.ownership.to!string
              ~ "' is not supported (requires a pointer to an instance pointer with full ownership, or a Wrap"
              ~ " parameter with transfer none and a gid-borrow owner)", pa);
        }

        // Callback output arrays are allocated by the delegate wrapper, so the caller must take full ownership.
        // InOut arrays and input arrays of inline structures are only supported without ownership transfer.
        if (pa.containerType == ContainerType.Array && !pa.callerAllocates
            && ((pa.direction == ParamDirection.Out && pa.ownership != Ownership.Full)
            || (pa.direction == ParamDirection.InOut && pa.ownership != Ownership.None)
            || (pa.direction == ParamDirection.In && pa.ownership != Ownership.None && pa.elemTypes.length == 1
            && pa.elemTypes[0].kind.among(Opaque, Boxed, Wrap, Reffed) && pa.arrayPtrDepth == 1)))
          disableCallback(__FILE__, __LINE__, pa.direction.to!string ~ " array parameter '" ~ pa.name.to!string
            ~ "' in callback with ownership '" ~ pa.ownership.to!string ~ "' is not supported", pa);

        // Callback output containers are created by the delegate wrapper, so the caller must take full ownership
        if (pa.containerType != ContainerType.None && pa.containerType != ContainerType.Array
            && pa.direction != ParamDirection.In && (pa.direction == ParamDirection.InOut || pa.ownership != Ownership.Full))
          disableCallback(__FILE__, __LINE__, pa.direction.to!string ~ " container parameter '" ~ pa.name.to!string
            ~ "' in callback with ownership '" ~ pa.ownership.to!string ~ "' is not supported", pa);

        // No D owner can keep an output structure (Wrap structures are D GC memory) alive for C, only full transfer. Struct and Wrap values can be copied
        if (pa.direction == ParamDirection.Out && pa.cType.countStars == 2
            && (pa.kind == StructAlias || (pa.kind.among(Struct, Wrap) && pa.ownership != Ownership.Full)))
          disableCallback(__FILE__, __LINE__, "Out structure pointer parameter '" ~ pa.name.to!string
            ~ "' in callback with ownership '" ~ pa.ownership.to!string ~ "' is not supported", pa);

        if (pa.containerType == ContainerType.Array && pa.direction != ParamDirection.In && pa.callerAllocates)
          disableCallback(__FILE__, __LINE__, "caller allocated output array parameter '" ~ pa.name.to!string
            ~ "' in callback is not supported", pa);
      }

      // Delegate wrappers would need to create arrays of a C requested size
      with (FuncType) if (pa.isArraySize && funcType.among(Callback, Signal, VirtualMethod))
        disableCallback(__FILE__, __LINE__, "array size parameter '" ~ pa.name.to!string ~ "' in "
          ~ funcType.to!string.toLower ~ " is not supported", pa);

      // Signal array parameters are passed as a gpointer, so an element C type can't distinguish inline structures from pointers
      with (TypeKind) if (funcType == FuncType.Signal && pa.containerType == ContainerType.Array
          && pa.elemTypes.length == 1 && pa.elemTypes[0].kind.among(Opaque, Boxed, Wrap, Reffed))
        disableFunc(__FILE__, __LINE__, "signal array parameter '" ~ pa.name.to!string ~ "' of '"
          ~ pa.elemTypes[0].kind.to!string ~ "' elements is not supported", pa);

      // Resolve parameter type aliases to see if any are disabled and disable parameter if so
      for (TypeNode tn = pa.typeObject; tn; tn = typeRepo.typeObjectHash.get((cast(Alias)tn).dType, null))
      {
        if (tn.active != Active.Enabled)
          pa.active = tn.active;

        if (!cast(Alias)tn)
          break;
      }

      if (pa.active != Active.Enabled && pa.active != Active.Ignored)
        disableFunc(__FILE__, __LINE__, "Parameter '" ~ pa.name.to!string ~ "' of type '" ~ pa.dType.to!string ~ "' is disabled", pa);
    }

    with (FuncType) if (funcType.among(Constructor, Function, Method, VirtualMethod))
    {
      bool optionalNotOk;
      foreach (pa; params.retro) // Loop in reverse over params to verify optional parameters
      {
        if (!pa.isDParam)
          continue;

        if (pa.optional || pa.nullable) // optional or nullable set? We treat them the same.
        { // Verify it is a supported parameter type
          if (pa.direction == ParamDirection.Out
            || (pa.direction == ParamDirection.InOut && pa.cType.countStars == 2))
          {
            optionalNotOk = true;
            infoWithLoc(__FILE__, __LINE__, pa.xmlLocation, "Optional not supported for parameter '"
              ~ pa.fullDName.to!string ~ "' with " ~ pa.direction.to!string ~" direction");
          }
          // Note: void* is currently classified as Basic kind due to how GIR represents it.
          // Ideally it should be Pointer kind, but changing this requires broader refactoring.
          // For now, we explicitly check for void* as a special case for optional parameters.
          else with (TypeKind) if (!pa.kind.among(String, Callback, Container, Pointer, Opaque, Wrap, Boxed, Reffed,
            Object, Interface) && !(pa.kind == Basic && pa.direction == ParamDirection.In
            && pa.dType.among("void*"d, "const(void)*"d))
            && !(pa.kind.among(Struct, StructAlias) && pa.direction == ParamDirection.In && pa.cType.countStars == 1))
          {
            optionalNotOk = true;
            infoWithLoc(__FILE__, __LINE__, pa.xmlLocation, "Optional not supported for parameter '"
              ~ pa.fullDName.to!string ~ "' of type '" ~ pa.fullDType.to!string ~ "' kind '"
              ~ pa.kind.to!string ~  "'");
          }
          else if (optionalNotOk)
            infoWithLoc(__FILE__, __LINE__, pa.xmlLocation, "Optional not supported for parameter '"
              ~ pa.fullDName.to!string ~ "' as other non-optional parameters follow it");
          else
            pa.isOptional = true;
        }
        else // Optional is not OK for parameters before a non-optional param
          optionalNotOk = true;
      }
    }

    if (active == Active.Enabled && unmapFunc.length > 0)
    {
      if (auto mp = mapParam)
        if (auto target = cast(Structure)mp.typeObject)
          target.isMapScopeTarget = true;
    }
  }

  /**
   * Verify a virtual method and resolve the class structure field containing its C implementation pointer (see
   * vfuncClassStruct and vfuncField). Virtual methods which can't be bound yet are skipped (Active.Ignored) with an
   * info message instead of a warning, since the invoker method remains the primary API. The skip reason is stored
   * in vfuncSkipReason for the virtual method summary.
   * Returns: true if the virtual method is supported, false if it was skipped
   */
  private bool verifyVirtualMethod()
  {
    bool skip(string reason, string detail = null)
    {
      active = Active.Ignored;
      vfuncSkipReason = reason;
      infoWithLoc(__FILE__, __LINE__, xmlLocation, "Skipping virtual method '" ~ fullDName.to!string ~ "': " ~ reason
        ~ (detail.length > 0 ? " " ~ detail : ""));
      return false;
    }

    auto st = cast(Structure)parent;
    auto isIface = st && st.kind == TypeKind.Interface;

    if (!st || (!isIface && (st.kind != TypeKind.Object || !st.isGObjectDerived)))
      return skip("not a GObject class or interface");

    if (isIface && st.glibGetType.empty)
      return skip("interface without a GType");

    if (!hasInstanceParam)
      return skip("no instance parameter");

    auto classStruct = st.glibTypeStruct.empty ? null : cast(Structure)repo.findTypeObject(st.glibTypeStruct);

    if (!classStruct)
      return skip(isIface ? "interface structure not found" : "class structure not found", "'"
        ~ st.glibTypeStruct.to!string ~ "'");

    auto found = classStruct.fields.find!(x => x.name == origName);

    if (found.empty)
      return skip(isIface ? "no interface structure field" : "no class structure field", "'" ~ classStruct.cType.to!string ~ "." ~ origName.to!string ~ "'");

    vfuncClassStruct = classStruct;
    vfuncField = found.front;
    return true;
  }

  /**
   * Get function prototype string for function.
   * Returns: Function prototype string which intentially omits the function name for definition by the caller.
   */
  dstring getCPrototype(dstring funcName = "function")
  {
    dstring proto = returnVal.cType ~ " " ~ funcName ~ "(";

    foreach (i, p; params)
      proto ~= (i > 0 ? ", "d : "") ~ p.cType ~ " " ~ repo.defs.symbolName(p.name.camelCase);

    if (throws)
      proto ~= (params.length > 0 ? ", "d : ""d) ~ "GError** _err";

    return proto ~ ")";
  }

  /**
   * Get delegate prototype for a callback.
   */
  dstring getDelegPrototype()
  {
    dstring proto = "alias " ~ dName ~ " = " ~ returnVal.fullDType ~ " delegate(";

    foreach (p; params)
    {
      if (p.isClosure || p.isArrayLength)
        continue;

      if (proto[$ - 1] != '(')
        proto ~= ", ";

      proto ~= p.directionStr ~ p.fullDType ~ " " ~ repo.defs.symbolName(p.dName);
    }

    if (throws) // If a delegate throws GErrors, pass the GError** directly to the delegate
    {
      if (proto[$ - 1] != '(')
        proto ~= ", ";

      proto ~= "GError **_err";
    }

    return proto ~ ");";
  }

  /**
   * Construct a GError Exception class from a "error_quark" function.
   * Returns: D code for the GError exception.
   */
  dstring constructException()
  {
    assert (name.endsWith("error_quark"));

    dstring output;

    auto exceptionName = name[0 .. $ - "error_quark".length];

    auto st = getParentByType!Structure;

    if (!st)
      throw new Exception("Cannot construct exception class from function " ~ fullDName.to!string);

    if (!exceptionName.empty)
      exceptionName = st.origDType ~ exceptionName.stripRight("_").camelCase(true);
    else
      exceptionName = st.origDType;

    output = "class " ~ exceptionName ~ "Exception : ErrorWrap\n{\n";
    output ~= "this(GError* err, Flag!\"Take\" take) nothrow\n{\nsuper(err, take);\n}\n\n";
    output ~= "this(Code code, string msg) nothrow\n{\nsuper(" ~ st.fullDType ~ "." ~ dName ~ ", cast(int)code, msg);\n}\n";
    output ~= "\nalias Code = " ~ exceptionName ~ "Error;\n}";

    return output;
  }

  /**
   * Search a class' ancestry for a conflicting method (requiring an alias or override).
   * Params:
   *   st = Structure to search parent ancestry of (null will search from parent of function's class)
   *   outConforms = Output value set to true if matching method conforms
   * Returns: The ancestor class containing the conflicting method or null if none
   */
  Structure findMethodConflict(Structure st, out bool outConforms)
  {
    if (!st) // If klass not specified, use this function's klass parent
      st = cast(Structure)parent ? (cast(Structure)parent).parentStruct : null;

    if (isStatic || !funcType.among(FuncType.Method, FuncType.VirtualMethod) || !st || st.structType != StructType.Class)
      return null;

    auto methodName = dName;

    for (auto klass = st; klass; klass = klass.parentStruct)
    {
      auto node = klass.dMethodHash.get(methodName, null);
      auto cmpFunc = cast(Func)node;

      if (cmpFunc && cmpFunc.shadowedByFunc) // If the method is shadowed by another one, use it instead, must do this before checking node.active
      {
        cmpFunc = cmpFunc.shadowedByFunc;
        node = cmpFunc;
      }

      if (!node || node.active != Active.Enabled)
        continue;

      if (cmpFunc) // Regular function method?
      { // Check if the method conforms to the parent class method (identical or derived parameters/return value of ancestor method)
        outConforms = (params.length == cmpFunc.params.length // Same number of parameters
          && (returnVal is null) == (cmpFunc.returnVal is null) // Both have return value or both do not
          && (returnVal.typeEqual(cmpFunc.returnVal) // Return value D types are equal
            || structIsDerived(cmpFunc.returnVal.typeObject, returnVal.typeObject)) // or child method return type is derived from parent return type
          && zip(cmpFunc.params.filter!(x => !x.isInstanceParam), params.filter!(x => !x.isInstanceParam))
            .filter!(t => !t[0].typeEqual(t[1])).empty); // All arguments types match (not including instance types)

        return klass;
      }
      else if (auto cmpProp = cast(Property)node) // Property method
      {
        outConforms = cmpProp.checkGetter(this) || cmpProp.checkSetter(this);
        return klass;
      }
    }

    return null;
  }

  override void toJson(ref JSONValue js)
  {
    super.toJson(js);

    js["name"] = _name;
    js["origName"] = origName;
    js["funcType"] = funcType.to!string;
    js["cName"] = cName;
    js.jsonSetNonDefault("returnVal", returnVal);
    js.jsonSetNonDefault("params", params);
    js.jsonSetNonDefault("closureParam", closureParam);
    js.jsonSetNonDefault("closureField", closureField);
    js.jsonSetNonDefault("isCtor", isCtor);
    if (shadowedByFunc) js["shadowedByFunc"] = shadowedByFunc.fullDName;
    if (shadowsFunc) js["shadowsFunc"] = shadowsFunc.fullDName;
    js.jsonSetNonDefault("nullable", nullable);
    js.jsonSetNonDefault("version", version_);
    js.jsonSetNonDefault("shadowedBy", shadowedBy);
    js.jsonSetNonDefault("shadows", shadows);
    js.jsonSetNonDefault("invoker", invoker);
    js.jsonSetNonDefault("movedTo", movedTo);
    js.jsonSetNonDefault("introspectable", introspectable);
    js.jsonSetNonDefault("throws", throws);
    js.jsonSetNonDefault("sigAction", action);
    js.jsonSetNonDefault("sigDetailed", detailed);
    js.jsonSetNonDefault("sigNoHooks", noHooks);
    js.jsonSetNonDefault("sigNoRecurse", noRecurse);

    if (deprecated_)
    {
      js["deprecated"] = true;
      js.jsonSetNonDefault("deprecatedVersion", deprecatedVersion);
    }

    if (when != SignalWhen.Unknown)
      js["sigWhen"] = when.to!string;
  }

  private dstring _name; /// Name of function
  dstring origName; /// Original name
  FuncType funcType; /// Function type
  dstring cName; /// C type name (Gir c:identifier)
  ReturnValue returnVal; /// Return value type
  Param[] params; /// Parameters
  Param closureParam; /// Closure data parameter or null (Callback only)
  dstring unmapFunc; /// Custom "gid-unmap" attribute: C function which unmaps the structure filled by this map function (see mapParam)
  dstring mapSourceName; /// Custom "gid-map-source" attribute: name of the mapped source parameter (instance if not set)
  dstring closureField; /// Custom "gid-closure-field" attribute "<paramName>.<fieldName>": closure data is read from a C struct field of a callback parameter instead of a closure parameter (Callback only)
  Param closureFieldParam; /// Resolved parameter for closureField (set in verify)
  dstring closureFieldName; /// Resolved structure field name for closureField (set in verify)
  bool isCtor; /// Set for the primary constructor of an instance (not a Gir field)
  Structure vfuncClassStruct; /// Class structure containing the C implementation pointer of a virtual method (set in verify)
  bool vfuncQualified; /// Interface vfunc method name is qualified with the interface name (name collision, see Defs.qualifyIfaceVfuncNames)
  Field vfuncField; /// Class structure field of the C implementation pointer of a virtual method (set in verify)
  string vfuncSkipReason; /// Reason a virtual method was skipped (set in verify, null if not skipped by verify)
  string noTrampolineReason; /// Reason a virtual method has no C trampoline and can't be overridden (set in verify)
  Func shadowedByFunc; /// Resolved function object for shadowedBy
  Func shadowsFunc; /// Resolved function object for shadows

  bool nullable; /// Nullable return value pointer

  dstring version_; /// Version
  dstring shadowedBy; /// Function which shadows this
  dstring shadows; /// Function that this shadows
  dstring invoker; /// Invoker method
  dstring movedTo; /// Function moved to name

  bool introspectable = true; /// Introspectable?
  bool throws; /// Throws exception?
  /// Signal action flag. When true, the signal can be triggered via g_signal_emit() and
  /// represents a user-activatable action (e.g., button clicks, menu selections).
  bool action;
  bool detailed; /// Signal detailed (indicates the signal accepts a detail string)
  /// Signal no-hooks flag. When true, emission hooks cannot be installed for this signal.
  /// Emission hooks allow monitoring all emissions of a signal.
  bool noHooks;
  /// Signal no-recurse flag. When true, prevents recursive signal emission.
  /// If the signal is emitted while already being processed, the new emission is queued.
  bool noRecurse;

  bool deprecated_; /// Deprecated
  dstring deprecatedVersion; /// Deprecated version
  SignalWhen when; /// Signal when
}

enum FuncType
{
  Unknown = -1,
  Function,
  Callback,
  Constructor,
  Signal,
  Method,
  VirtualMethod,
  FuncMacro,
}

immutable dstring[] FuncTypeValues = [
  "function", "callback", "constructor", "glib:signal", "method",
  "virtual-method", "function-macro"
];

enum SignalWhen
{
  Unknown = -1,
  First,
  Last,
  Cleanup,
}

immutable dstring[] SignalWhenValues = ["first", "last", "cleanup"];

module code_writer;

import std.algorithm : cmp;
import std.file : fileRead = read, fileWrite = write;
import std_includes;

import line_tracker;
import utils : stripComment;

/**
 * Code writer object.
 * Automatically indents D code.
 * Provides some file update build optimizations (only writes existing files if changed).
 */
class CodeWriter
{
  this(string fileName, dstring[] content = [])
  {
    this.fileName = fileName;
    lines ~= content;
  }

  this(string fileName, dstring content)
  {
    this(fileName, content.splitLines);
  }

  CodeWriter opOpAssign(string op)(dstring[] rhs, string file = __FILE__, size_t line = __LINE__) if (op == "~")
  {
    if (LineTracker.enable)
    {
      auto key = SourceInfo(file, cast(uint)line);

      foreach (i; 1 .. rhs.length + 1)
      {
        auto writeLine = new SourceInfo(fileName, cast(uint)(lines.length + i));
        sourceLineMap[key] ~= writeLine;
        lineTrackerLines ~= writeLine; // Store pointer to output file info to update it on insert
      }
    }

    lines ~= rhs;

    return this;
  }

  CodeWriter opOpAssign(string op)(dstring rhs, string file = __FILE__, size_t line = __LINE__) if (op == "~")
  { // Remove end newline to have identical behavior of raw text append
    if (rhs.endsWith('\n'))
      rhs = rhs[0 .. $ - 1];

    if (rhs == "")
      return this.opOpAssign!"~"([""], file, line);

    return this.opOpAssign!"~"(rhs.splitLines, file, line);
  }

  CodeWriter opOpAssign(string op)(LineTracker tracker) if (op == "~")
  {
    foreach(info; tracker.lines)
      this.opOpAssign!"~"(info.line, info.file, info.lineNumber);

    return this;
  }

  /**
   * Get the length (in lines) of the code writer data.
   * Returns: Number of lines stored
   */
  uint length()
  {
    return cast(uint)lines.length;
  }

  /**
   * Insert a single line into a code writer.
   * Params:
   *   pos = Position to insert at in the line buffer (< 0 or >= line buffer length to append)
   *   ins = Line to insert
   */
  void insert(int pos, dstring ins)
  {
    insert(pos, ins.splitLines);
  }

  /**
   * Insert lines into a code writer.
   * Params:
   *   pos = Position to insert at in the line buffer (< 0 or >= line buffer length to append)
   *   ins = Slice of lines to insert
   */
  void insert(int pos, dstring[] ins)
  {
    if (pos < 0 || pos > lines.length)
      pos = cast(int)lines.length;

    if (pos < lines.length)
      lines = lines[0 .. pos] ~ ins ~ lines[pos .. $];
    else
      lines = lines[0 .. pos] ~ ins;

    if (LineTracker.enable) // Update line tracker output lines if they come after the insert
      foreach (pWriteLine; lineTrackerLines)
        if (pWriteLine.line > pos)
          pWriteLine.line += ins.length;
  }

  /**
   * Insert lines immediately after every `template Name()` `{` pair.
   * Used to add static imports inside mixin templates, which expand where they are mixed in.
   * Params:
   *   ins = Slice of lines to insert
   */
  void insertAfterTemplateOpens(dstring[] ins)
  {
    if (ins.empty)
      return;

    int[] pos;

    foreach (i, line; lines)
    {
      if (i + 1 < lines.length && line.stripLeft.startsWith("template ") && line.stripRight.endsWith("()")
          && lines[i + 1].strip == "{")
        pos ~= cast(int)(i + 2);
    }

    foreach_reverse (p; pos)
      insert(p, ins);
  }

  /**
   * Return the contents of the last line.
   * Returns: The last line or null if no lines have been added
   */
  dstring lastLine()
  {
    return lines.length > 0 ? lines[$ - 1] : null;
  }

  void write()
  {
    if (!exists(fileName.dirName()))
      mkdirRecurse(fileName.dirName());

    dstring content;
    uint indent;
    bool indentStatement; // Used for indenting a single line after a control statement without a open/close brace block

    foreach (line; lines)
    {
      if (!inComment)
      {
        if (line.startsWith("/*")) // Start of multi-line comment?
          inComment = true;
        else if (line.startsWith('}') && indent >= 2) // End brace for a control block?
          indent -= 2;
        else if (line.startsWith('{'))
          indentStatement = false; // Don't add single statement indent if indent statement is followed by an open brace

        auto calcIndent = indent + (indentStatement ? 2 : 0); // Indent statements without braces
        auto stripLine = line.strip;

        if (stripLine.length > 0)
          content ~= (cast(dchar)' ').repeat(calcIndent).array ~ stripLine ~ "\n"d;
        else
          content ~= "\n";
      }
      else
        content ~= (cast(dchar)' ').repeat(indent).array ~ line ~ "\n";

      indentStatement = false;

      if (inComment)
      {
        if (line.endsWith("*/")) // End of multi-line comment?
          inComment = false;
      }
      else if (line.startsWith('{')) // Open brace for a control block increases indent
        indent += 2;
      else
      {
        auto l = line.stripComment;
        if (l == "else" || (l.endsWith(")") && ["for ", "foreach ", "if ", "static if ", "version(", "while "]
            .filter!(x => line.startsWith(x)).empty != true))
          indentStatement = true;
      }
    }

    string strContent = content.to!string;

    // Only write file if it has changed, to optimize builds
    if (!exists(fileName) || fileRead(fileName) != strContent)
      fileWrite(fileName, strContent);
  }

  struct SourceInfo
  {
    string file;
    uint line;

    int opCmp(ref const SourceInfo other) const
    {
      auto fileCmp = cmp(file, other.file);
      if (fileCmp != 0) return fileCmp;
      return cast(int)(line - other.line);
    }
  }

  static SourceInfo*[][SourceInfo] sourceLineMap; // Source {file, line} -> Written {fileName, index}[]

private:
  string fileName; // Name of file the buffer will be written to
  bool inComment; // True if inside a multi-line comment
  dstring[] lines; // Array of lines
  SourceInfo*[] lineTrackerLines; // Pointer array of line tracker lines for this CodeWriter stored to sourceLineMap (to update lines on insert)
}

// Constructor and length
unittest
{
  auto w = new CodeWriter("test.d", ["line1"d, "line2"d, "line3"d]);
  assert(w.length == 3);

  // Empty constructor
  auto w2 = new CodeWriter("test.d");
  assert(w2.length == 0);

  // Single string constructor splits on newlines
  auto w3 = new CodeWriter("test.d", "alpha\nbeta\ngamma"d);
  assert(w3.length == 3);
}

// lastLine
unittest
{
  auto w = new CodeWriter("test.d");
  // Empty writer returns null
  assert(w.lastLine() is null);

  w ~= "first"d;
  assert(w.lastLine() == "first"d);

  w ~= "second"d;
  assert(w.lastLine() == "second"d);

  // With initial content
  auto w2 = new CodeWriter("test.d", ["a"d, "b"d, "c"d]);
  assert(w2.lastLine() == "c"d);
}

// opOpAssign (append)
unittest
{
  // Append single string line
  auto w = new CodeWriter("test.d");
  w ~= "hello"d;
  assert(w.length == 1);
  assert(w.lastLine() == "hello"d);

  // Append array of lines
  w ~= ["line1"d, "line2"d];
  assert(w.length == 3);
  assert(w.lastLine() == "line2"d);

  // Append multi-line string (split on \n)
  auto w2 = new CodeWriter("test.d");
  w2 ~= "alpha\nbeta"d;
  assert(w2.length == 2);
  assert(w2.lastLine() == "beta"d);

  // Trailing newline is stripped before split
  auto w3 = new CodeWriter("test.d");
  w3 ~= "foo\n"d;
  assert(w3.length == 1);
  assert(w3.lastLine() == "foo"d);
}

// insert
unittest
{
  // Insert at specific position
  auto w = new CodeWriter("test.d", ["a"d, "b"d, "d"d]);
  w.insert(2, "c"d);
  assert(w.length == 4);

  // Insert at position 0 (beginning)
  auto w2 = new CodeWriter("test.d", ["second"d, "third"d]);
  w2.insert(0, "first"d);
  assert(w2.length == 3);
  assert(w2.lastLine() == "third"d);

  // Insert beyond end appends
  auto w3 = new CodeWriter("test.d", ["a"d]);
  w3.insert(99, "b"d);
  assert(w3.length == 2);
  assert(w3.lastLine() == "b"d);

  // Insert at negative position appends
  auto w4 = new CodeWriter("test.d", ["x"d]);
  w4.insert(-1, "y"d);
  assert(w4.length == 2);
  assert(w4.lastLine() == "y"d);

  // Insert array of lines
  auto w5 = new CodeWriter("test.d", ["a"d, "e"d]);
  w5.insert(1, ["b"d, "c"d, "d"d]);
  assert(w5.length == 5);

  auto w6 = new CodeWriter("test.d", [
    "template FooT()"d, "{"d, "  int x;"d, "}"d, ""d,
    "template FooGidBuilderT()"d, "{"d, "  int y;"d, "}"d
  ]);
  w6.insertAfterTemplateOpens(["  static import gid.gobject2.object;"d, ""d]);
  assert(w6.length == 13);
  assert(w6.lastLine() == "}"d);
}


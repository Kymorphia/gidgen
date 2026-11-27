/// GIR export across D namespaces: the "widgets" library, with a GIR version (see feat_gir_mixer)
module feat_gir_widgets;

import gid.gobject2.object : DigInterfaceExport, DigObjectExport, DigNamespace, ObjectWrap, digMethod, digProperty,
  digVirtual;

mixin DigNamespace!("GidgenWidgets", "1.0");

/// Exported interface used by the other namespace
interface Turnable
{
  mixin DigInterfaceExport;

  @digVirtual int vfuncTurn(int steps);
}

/// Exported class used by the other namespace
class Knob : ObjectWrap
{
  mixin DigObjectExport;

  @digProperty double level = 0.5;

  @digVirtual protected double vfuncScaled(double factor) { return level * factor; }
}

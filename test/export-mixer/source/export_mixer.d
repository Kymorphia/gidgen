/**
 * D shared library exporting types of the GidgenMixer namespace which use the types of the GidgenExport namespace
 * (libgidgen-export.so, export_lib.d): the GIR includes GidgenExport-1.0 and refers to GidgenExport.Virt.
 */
module export_mixer;

import export_lib : ExportShape, ExportVirt;
import gid.gobject2.object : DigGirInfo, DigObjectExport, DigGirMain, DigNamespace, ObjectWrap, digMethod, digProperty,
  digSignal;

mixin DigNamespace!("GidgenMixer", "1.0");

// The gir configuration writes GidgenMixer-1.0.gir (the version comes from DigNamespace)
version (DigGir) mixin DigGirMain!(DigGirInfo("GidgenMixer", "libgidgen-mixer.so"), export_mixer);

/// GidgenMixerChannel: methods, a property and a signal with GidgenExport types
class Channel : ObjectWrap
{
  mixin DigObjectExport;

  @digProperty ExportVirt knob;

  this()
  {
    super();
    knob = new ExportVirt;
    knob.title = "gain";
  }

  @digMethod ExportVirt getGainKnob()
  {
    return knob;
  }

  @digMethod void setGainKnob(ExportVirt k)
  {
    knob = k;
    emitKnobChanged(k);
  }

  @digMethod int sidesOf(ExportShape shape)
  {
    return shape.sides;
  }

  @digSignal void knobChanged(ExportVirt k) {}
}

/// GidgenMixerFancyVirt, a subclass of GidgenExportVirt
class FancyVirt : ExportVirt
{
  mixin DigObjectExport;

  override protected int vfuncScale(int x)
  {
    return x * 3;
  }
}

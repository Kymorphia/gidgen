/// Mixin template from another module for feat_export_mixin (like std.signals.Signal)
module export_mixin_helper;

/// Public members which DiG must not export automatically
mixin template Notifier(T)
{
  alias slot_t = void delegate(T);

  void emit(T value)
  {
    foreach (slot; slots)
      slot(value);
  }

  void connect(slot_t slot)
  {
    slots ~= slot;
  }

  @property size_t slotCount()
  {
    return slots.length;
  }

  private slot_t[] slots;
}

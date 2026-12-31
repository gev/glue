import 'package:glue/ir.dart';
import 'package:material_ui/material_ui.dart';

/// Position of the popup menu relative to its button.
final popupMenuPosition = IrObject({
  'over': IrNativeValue(Value(PopupMenuPosition.over)),
  'under': IrNativeValue(Value(PopupMenuPosition.under)),
});

import 'package:flutter/widgets.dart';
import 'package:glue/ir.dart';

/// How a flexible child uses the space allocated by its parent.
final flexFit = IrObject({
  'tight': IrNativeValue(Value(FlexFit.tight)),
  'loose': IrNativeValue(Value(FlexFit.loose)),
});

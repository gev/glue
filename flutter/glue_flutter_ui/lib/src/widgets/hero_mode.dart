import 'package:flutter/widgets.dart';
import 'package:glue/error.dart';
import 'package:glue/eval.dart';
import 'package:glue/ir.dart';
import 'package:glue_flutter_ui/utils/widget_properties.dart';

/// Controls whether descendant Heroes participate in route transitions.
final Ir heroMode = IrNativeFunc(_heroMode);

Eval<Ir> _heroMode(Ir props) {
  final properties = WidgetProperties(props);
  final child = properties.child;
  if (child == null) {
    return throwError(wrongArgumentType(['Property `child` required']));
  }

  final widget = HeroMode(
    key: properties.key,
    enabled: properties.getBool('enabled') ?? true,
    child: child,
  );
  return Eval.pure(IrNativeValue(Value(widget)));
}

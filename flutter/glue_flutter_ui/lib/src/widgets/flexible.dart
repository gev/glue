import 'package:flutter/widgets.dart';
import 'package:glue/error.dart';
import 'package:glue/eval.dart';
import 'package:glue/ir.dart';
import 'package:glue_flutter_ui/utils/widget_properties.dart';

/// Creates a Flutter Flexible from (flexible :child widget :fit flex-fit.loose).
final Ir flexible = IrNativeFunc(flexibleImpl);

Eval<Ir> flexibleImpl(Ir props) => _createFlexible(WidgetProperties(props));

Eval<Ir> _createFlexible(WidgetProperties properties) {
  final child = properties.child;
  if (child == null) {
    return throwError(wrongArgumentType(['flexible requires a widget :child']));
  }
  final widget = Flexible(
    key: properties.key,
    flex: properties.getInt('flex') ?? 1,
    fit: properties.getValue<FlexFit>('fit') ?? FlexFit.loose,
    child: child,
  );
  return Eval.pure(IrNativeValue(Value(widget)));
}

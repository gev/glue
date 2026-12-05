import 'package:flutter/widgets.dart';
import 'package:glue/error.dart';
import 'package:glue/eval.dart';
import 'package:glue/ir.dart';
import 'package:glue_flutter_ui/utils/widget_properties.dart';

/// PopScope widget function
/// Creates Flutter PopScope from Glue (pope-scope props) expressions
final Ir popScope = IrNativeFunc(popScopeImpl);

/// PopScope implementation - takes properties object
Eval<Ir> popScopeImpl(Ir props) => _createPopScope(WidgetProperties(props));

/// Create PopScope widget from properties
Eval<Ir> _createPopScope(WidgetProperties properties) {
  final child = properties.child;
  if (child == null) {
    return throwError(wrongArgumentType(['Property `child` required']));
  }
  return getRuntime().map((runtime) {
    final onPopInvoked = properties
        .getCallback<bool>('on-pop-invoked')
        ?.call(runtime);
    final popScopeWidget = PopScope(
      key: properties.key,
      canPop: properties.getBool('can-pop') ?? true,
      onPopInvokedWithResult: onPopInvoked == null
          ? null
          : (didPop, _) => onPopInvoked(didPop),
      child: child,
    );
    return IrNativeValue(Value(popScopeWidget));
  });
}

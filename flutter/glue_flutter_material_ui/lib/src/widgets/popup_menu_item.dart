import 'package:glue/error.dart';
import 'package:glue/eval.dart';
import 'package:glue/ir.dart';
import 'package:glue_flutter_ui/utils/widget_properties.dart';
import 'package:material_ui/material_ui.dart';

/// Creates a PopupMenuItem whose value is passed to the button's on-selected.
final Ir popupMenuItem = IrNativeFunc(popupMenuItemImpl);

Eval<Ir> popupMenuItemImpl(Ir props) =>
    _createPopupMenuItem(WidgetProperties(props));

Eval<Ir> _createPopupMenuItem(WidgetProperties properties) {
  // Flutter requires the child argument but permits an explicit null.
  final child = properties.child;
  if (child == null && properties.get('child') is! IrVoid) {
    return throwError(wrongArgumentType(['popup-menu-item requires :child']));
  }
  return getRuntime().map((runtime) {
    final value = properties.get('value');
    final item = PopupMenuItem<Ir>(
      key: properties.key,
      value: value is IrVoid ? null : value,
      onTap: properties.getVoidCallback('on-tap')?.call(runtime),
      enabled: properties.getBool('enabled') ?? true,
      height: properties.getDouble('height') ?? kMinInteractiveDimension,
      padding: properties.getValue<EdgeInsets>('padding'),
      textStyle: properties.getValue<TextStyle>('text-style'),
      labelTextStyle:
          properties.getValue<WidgetStateProperty<TextStyle?>>(
            'label-text-style',
          ) ??
          wrapWidgetStateProperty(
            properties.getValue<TextStyle>('label-text-style'),
          ),
      mouseCursor: properties.getValue<MouseCursor>('mouse-cursor'),
      child: child,
    );
    return IrNativeValue(Value(item));
  });
}

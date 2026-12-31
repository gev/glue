import 'package:glue/context.dart';
import 'package:glue/error.dart';
import 'package:glue/eval.dart';
import 'package:glue/ir.dart';
import 'package:glue/runtime.dart';
import 'package:glue_flutter_ui/utils/widget_properties.dart';
import 'package:material_ui/material_ui.dart';

/// Creates a PopupMenuButton. The item builder runs each time the menu opens.
final Ir popupMenuButton = IrNativeFunc(popupMenuButtonImpl);

Eval<Ir> popupMenuButtonImpl(Ir props) =>
    _createPopupMenuButton(WidgetProperties(props));

Eval<Ir> _createPopupMenuButton(WidgetProperties properties) {
  final nativeBuilder = properties.getValue<PopupMenuItemBuilder<Ir>>(
    'item-builder',
  );
  final builder = properties.get('item-builder');
  if (nativeBuilder == null && (builder == null || !isCallable(builder))) {
    return throwError(wrongArgumentType([':item-builder must be a function']));
  }
  final icon = properties.getWidget('icon');
  final child = properties.child;
  if (icon != null && child != null) {
    return throwError(wrongArgumentType(['Pass either :child or :icon']));
  }
  return getRuntime().map((runtime) {
    final initialValue = properties.get('initial-value');
    final button = PopupMenuButton<Ir>(
      key: properties.key,
      itemBuilder: nativeBuilder ?? _itemBuilder(builder!, runtime),
      initialValue: initialValue is IrVoid ? null : initialValue,
      onOpened: properties.getVoidCallback('on-opened')?.call(runtime),
      onSelected:
          properties.getValue<PopupMenuItemSelected<Ir>>('on-selected') ??
          _onSelected(properties, runtime),
      onCanceled: properties.getVoidCallback('on-canceled')?.call(runtime),
      tooltip: properties.getString('tooltip'),
      elevation: properties.getDouble('elevation'),
      shadowColor: properties.getColor('shadow-color'),
      surfaceTintColor: properties.getColor('surface-tint-color'),
      padding:
          properties.getValue<EdgeInsetsGeometry>('padding') ??
          const EdgeInsets.all(8.0),
      menuPadding: properties.getValue<EdgeInsetsGeometry>('menu-padding'),
      borderRadius: properties.getValue<BorderRadius>('border-radius'),
      splashRadius: properties.getDouble('splash-radius'),
      icon: icon,
      iconSize: properties.getDouble('icon-size'),
      offset: properties.getValue<Offset>('offset') ?? Offset.zero,
      enabled: properties.getBool('enabled') ?? true,
      shape: properties.getValue<ShapeBorder>('shape'),
      color: properties.getColor('color'),
      iconColor: properties.getColor('icon-color'),
      enableFeedback: properties.getBool('enable-feedback'),
      constraints: properties.getValue<BoxConstraints>('constraints'),
      position: properties.getValue<PopupMenuPosition>('position'),
      clipBehavior: properties.getValue<Clip>('clip-behavior') ?? Clip.none,
      useRootNavigator: properties.getBool('use-root-navigator') ?? false,
      popUpAnimationStyle: properties.getValue<AnimationStyle>(
        'pop-up-animation-style',
      ),
      routeSettings: properties.getValue<RouteSettings>('route-settings'),
      style: properties.getValue<ButtonStyle>('style'),
      requestFocus: properties.getBool('request-focus'),
      child: child,
    );
    return IrNativeValue(Value(button));
  });
}

PopupMenuItemBuilder<Ir> _itemBuilder(Ir builder, Runtime runtime) {
  return (context) {
    final result = runEval(
      apply(builder, [IrNativeValue(Value(context))]),
      runtime.copyWith(
        context: putToContext<BuildContext>(runtime.context, context),
      ),
    );
    return result.match(
      (error) =>
          throw FlutterError('popup-menu-button :item-builder failed. $error'),
      (pair) {
        final items = pair.$1;
        if (items is! IrList) {
          throw FlutterError(
            'popup-menu-button :item-builder must return a list of PopupMenuEntry values.',
          );
        }
        return [
          for (final (index, item) in items.elements.indexed)
            to<PopupMenuEntry<Ir>>(item) ??
                (throw FlutterError(
                  'popup-menu-button :item-builder expected a PopupMenuEntry at index $index.',
                )),
        ];
      },
    );
  };
}

PopupMenuItemSelected<Ir>? _onSelected(
  WidgetProperties properties,
  Runtime runtime,
) {
  final callback = properties.getCallback<Ir>('on-selected')?.call(runtime);
  if (callback == null) return null;
  // apply evaluates its arguments. Keep a selected symbol or list as data.
  return (value) => callback(switch (value) {
    IrSymbol() ||
    IrDottedSymbol() ||
    IrList() ||
    IrObject() => IrList([const IrSymbol('quote'), value]),
    _ => value,
  });
}

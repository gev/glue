import 'package:flutter/widgets.dart';
import 'package:glue/eval.dart';
import 'package:glue/ir.dart';
import 'package:glue_flutter_ui/utils/widget_properties.dart';

/// IndexedStack widget function
/// Creates Flutter IndexedStack from Glue expressions
final Ir indexedStack = IrNativeFunc(indexedStackImpl);

/// IndexedStack implementation - takes properties object
Eval<Ir> indexedStackImpl(Ir props) =>
    _createIndexedStack(WidgetProperties(props));

/// Create IndexedStack widget from properties
Eval<Ir> _createIndexedStack(WidgetProperties properties) {
  final index = properties.getInt('index') ?? 0;
  final children = properties.children;
  final activeChildHeroesOnly =
      properties.getBool('active-child-heroes-only') ?? false;
  final indexedStackWidget = IndexedStack(
    key: properties.key,
    index: index,
    alignment:
        properties.getValue<Alignment>('alignment') ??
        AlignmentDirectional.topStart,
    textDirection: properties.getValue<TextDirection>('text-direction'),
    clipBehavior: properties.getValue<Clip>('clip-behavior') ?? Clip.hardEdge,
    sizing: properties.getValue<StackFit>('sizing') ?? StackFit.loose,
    children: activeChildHeroesOnly
        ? [
            for (final (position, child) in children.indexed)
              HeroMode(
                key: child.key == null ? null : ValueKey(child.key),
                enabled: position == index,
                child: child,
              ),
          ]
        : children,
  );
  return Eval.pure(IrNativeValue(Value(indexedStackWidget)));
}

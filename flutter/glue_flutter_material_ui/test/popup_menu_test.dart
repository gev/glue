import 'package:flutter_test/flutter_test.dart';
import 'package:glue/compile.dart';
import 'package:glue/context.dart';
import 'package:glue/eval.dart';
import 'package:glue/ir.dart';
import 'package:glue/lib/bool.dart';
import 'package:glue/lib/builtin.dart';
import 'package:glue/module.dart';
import 'package:glue/parse.dart';
import 'package:glue/runtime.dart';
import 'package:glue_flutter_material_ui/material_ui.dart';
import 'package:glue_flutter_ui/ui.dart';
import 'package:material_ui/material_ui.dart';

T _evaluate<T>(String code, [List<(String, Ir)> extra = const []]) {
  final runtime = Runtime.initial(
    envFromModules([
      builtinModule,
      boolModule,
      uiCoreModule,
      uiMaterialModule,
      nativeModule('test', extra),
    ]),
  );
  final ir = parseGlue(
    code,
  ).match((e) => throw FormatException(e.message), compile);
  return runEval(eval(ir), runtime).match(
    (error) => throw FormatException(error.toString()),
    (result) => to<T>(result.$1)!,
  );
}

void main() {
  test(
    'popup-menu-item has a required nullable child and Flutter defaults',
    () {
      final item = _evaluate<PopupMenuItem<Ir>>(
        '(popup-menu-item :child void)',
      );
      expect(item.child, isNull);
      expect(item.enabled, isTrue);
      expect(item.value, isNull);
      expect(item.height, kMinInteractiveDimension);
      expect(item.padding, isNull);
      expect(item.labelTextStyle, isNull);
      expect(item.onTap, isNull);
      expect(
        () => _evaluate<PopupMenuItem<Ir>>('(popup-menu-item :value 1)'),
        throwsFormatException,
      );
    },
  );

  test('popup-menu-item forwards styling and state-dependent text styles', () {
    final label = WidgetStateProperty.resolveWith<TextStyle?>(
      (states) => states.contains(WidgetState.disabled)
          ? const TextStyle(fontSize: 11)
          : null,
    );
    final item = _evaluate<PopupMenuItem<Ir>>(
      '''
      (popup-menu-item :key 3 :value 0 :enabled false :height 56
        :padding (edge-insets-all 9) :text-style (text-style :font-size 15)
        :label-text-style label :mouse-cursor cursor :child (text :text "A"))
    ''',
      [('label', toIr(label)), ('cursor', toIr(SystemMouseCursors.click))],
    );
    expect(item.key, const ValueKey<Ir>(IrInteger(3)));
    expect(item.value, const IrInteger(0));
    expect(item.enabled, isFalse);
    expect(item.height, 56);
    expect(item.padding, const EdgeInsets.all(9));
    expect(item.textStyle?.fontSize, 15);
    expect(item.labelTextStyle, same(label));
    expect(item.mouseCursor, SystemMouseCursors.click);
    expect((item.child as Text).data, 'A');
  });

  test(
    'button forwards native callbacks, positions and optional properties',
    () {
      List<PopupMenuEntry<Ir>> build(BuildContext context) => [];
      Ir? selected;
      void select(Ir value) => selected = value;
      for (final position in PopupMenuPosition.values) {
        final button = _evaluate<PopupMenuButton<Ir>>(
          '''
        (popup-menu-button :item-builder build :on-selected select
          :position popup-menu-position.${position.name} :initial-value 2
          :shadow-color "#123456" :surface-tint-color "#345678"
          :menu-padding (edge-insets-all 7) :border-radius (border-radius-circular 4)
          :icon-color "#56789a" :clip-behavior clip.hard-edge :use-root-navigator true
          :pop-up-animation-style animation :route-settings settings
          :style style :request-focus false)
      ''',
          [
            ('build', toIr(build)),
            ('select', toIr(select)),
            ('animation', toIr(AnimationStyle.noAnimation)),
            ('settings', toIr(const RouteSettings(name: '/test'))),
            ('style', toIr(const ButtonStyle())),
          ],
        );
        expect(button.itemBuilder, same(build));
        expect(button.position, position);
        expect(button.initialValue, const IrInteger(2));
        expect(button.shadowColor, const Color(0xff123456));
        expect(button.surfaceTintColor, const Color(0xff345678));
        expect(button.padding, const EdgeInsets.all(8));
        expect(button.menuPadding, const EdgeInsets.all(7));
        expect(button.borderRadius, BorderRadius.circular(4));
        expect(button.iconColor, const Color(0xff56789a));
        expect(button.clipBehavior, Clip.hardEdge);
        expect(button.useRootNavigator, isTrue);
        expect(button.popUpAnimationStyle, AnimationStyle.noAnimation);
        expect(button.routeSettings?.name, '/test');
        expect(button.style, const ButtonStyle());
        expect(button.requestFocus, isFalse);
        button.onSelected!(const IrInteger(3));
        expect(selected, const IrInteger(3));
      }
    },
  );

  testWidgets(
    'Glue builds on each open and receives the selected value unchanged',
    (tester) async {
      final calls = <Ir>[];
      final contexts = <BuildContext>[];
      final button = _evaluate<PopupMenuButton<Ir>>(
        r'''
      (popup-menu-button
        :child (text :text "Open")
        :item-builder (\ (context)
          (built context)
          (list (popup-menu-item :value 'piece :child (text :text "Choose")
              :on-tap (\ () (record "tap")))))
        :on-opened (\ () (record "opened"))
        :on-selected (\ (value) (record value))
        :on-canceled (\ () (record "canceled")))
    ''',
        [
          (
            'record',
            IrNativeFunc((value) {
              calls.add(value);
              return Eval.pure(const IrVoid());
            }),
          ),
          (
            'built',
            IrNativeFunc(
              (value) => getRuntime().map((runtime) {
                final context = to<BuildContext>(value)!;
                expect(
                  getFromContext<BuildContext>(runtime.context),
                  same(context),
                );
                contexts.add(context);
                return const IrVoid();
              }),
            ),
          ),
        ],
      );
      await tester.pumpWidget(
        MaterialApp(
          home: Scaffold(body: Center(child: button)),
        ),
      );
      expect(contexts, isEmpty);
      await tester.tap(find.text('Open'));
      await tester.pumpAndSettle();
      expect(contexts.single.widget, same(button));
      await tester.tap(find.text('Choose'));
      await tester.pumpAndSettle();
      expect(calls, [
        const IrString('opened'),
        const IrString('tap'),
        const IrSymbol('piece'),
      ]);
      await tester.tap(find.text('Open'));
      await tester.pumpAndSettle();
      expect(contexts, hasLength(2));
      await tester.tapAt(const Offset(2, 2));
      await tester.pumpAndSettle();
      expect(calls.last, const IrString('canceled'));
    },
  );

  test(
    'button requires a builder and disallows simultaneous icon and child',
    () {
      expect(
        () => _evaluate<PopupMenuButton<Ir>>(
          '(popup-menu-button :item-builder (list 1))',
        ),
        throwsFormatException,
      );
      expect(
        () => _evaluate<PopupMenuButton<Ir>>(r'''
      (popup-menu-button :item-builder (\ (ctx) '())
        :child (text :text "A") :icon (text :text "B"))
    '''),
        throwsFormatException,
      );
    },
  );

  testWidgets('a builder can return an empty list', (tester) async {
    final button = _evaluate<PopupMenuButton<Ir>>(
      r"(popup-menu-button :item-builder (lambda (ctx) '()))",
    );
    await tester.pumpWidget(MaterialApp(home: button));
    expect(button.itemBuilder(tester.element(find.byWidget(button))), isEmpty);
  });

  testWidgets('a malformed entry is reported instead of silently dropped', (
    tester,
  ) async {
    final button = _evaluate<PopupMenuButton<Ir>>(r'''
      (popup-menu-button :item-builder (\ (ctx) (list (text :text "A"))))
    ''');
    await tester.pumpWidget(MaterialApp(home: button));
    expect(
      () => button.itemBuilder(tester.element(find.byWidget(button))),
      throwsFlutterError,
    );
  });
}

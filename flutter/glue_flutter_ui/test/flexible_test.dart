import 'package:flutter/widgets.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:glue/compile.dart';
import 'package:glue/eval.dart';
import 'package:glue/ir.dart';
import 'package:glue/module.dart';
import 'package:glue/parse.dart';
import 'package:glue/runtime.dart';
import 'package:glue_flutter_ui/ui.dart';

Flexible _flexible(String code) {
  final ir = parseGlue(
    code,
  ).match((e) => throw FormatException(e.message), compile);
  return runEval(eval(ir), Runtime.initial(envFromModule(uiCoreModule))).match(
    (error) => throw FormatException(error.toString()),
    (result) => to<Flexible>(result.$1)!,
  );
}

void main() {
  test('flexible uses Flutter defaults and preserves the child', () {
    final widget = _flexible('(flexible :child (text :text "A"))');
    expect(widget.fit, FlexFit.loose);
    expect(widget.flex, 1);
    expect((widget.child as Text).data, 'A');
  });

  test('all FlexFit values, zero flex and a key pass through', () {
    for (final fit in FlexFit.values) {
      final widget = _flexible(
        '(flexible :key 7 :fit flex-fit.${fit.name} :flex 0 :child (sized-box :width 12))',
      );
      expect(widget.fit, fit);
      expect(widget.flex, 0);
      expect(widget.key, const ValueKey<Ir>(IrInteger(7)));
    }
  });

  test('flexible requires a child widget', () {
    expect(() => _flexible('(flexible :flex 2)'), throwsFormatException);
  });
}

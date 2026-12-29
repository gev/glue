import 'package:glue/lib/types.dart';
import 'package:glue/src/env.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/module.dart';
import 'package:test/test.dart';

import 'helpers.dart';

void main() {
  final env = envFromModule(typesModule);
  Ir type(String name) => lookupLocal(name, env)!;

  test('exports the same native module as Glue.Lib.Types', () {
    expect(typesModule.moduleName, 'types');
    expect(typesModule.exports, [
      'type',
      'valid?',
      'construct',
      'match',
      'union',
      'intersection',
      'difference',
      'complement',
      'Any',
      'Never',
      'Void',
      'Integer',
      'Float',
      'Number',
      'String',
      'Bool',
      'Symbol',
      'List',
      'Object',
    ]);
  });

  final samples = <String, Ir>{
    'Void': const IrVoid(),
    'Integer': const IrInteger(1),
    'Float': const IrFloat(1.0),
    'Bool': const IrBool(false),
    'String': const IrString('red'),
    'Symbol': const IrSymbol('red'),
    'Object': IrObject({}),
  };
  final values = [...samples.values, IrList([])];
  for (final name in samples.keys) {
    test('$name accepts only its IR representation', () {
      expect(membership(type(name), values), [
        for (final key in samples.keys) name == key,
        false,
      ]);
    });
  }
  test('Any, Never and Number', () {
    expect(membership(type('Any'), values), everyElement(isTrue));
    expect(membership(type('Never'), values), everyElement(isFalse));
    expect(membership(type('Number'), values), [
      false,
      true,
      true,
      false,
      false,
      false,
      false,
      false,
    ]);
  });
}

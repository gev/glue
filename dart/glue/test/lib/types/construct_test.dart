import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/types/construct.dart';
import 'package:test/test.dart';

import 'helpers.dart';

void main() {
  test('construct returns the original value', () {
    const value = IrInteger(1);
    expect(run(invoke(constructImpl(one), value)), same(value));
  });

  test('construct rejects nonmembers', () {
    rejects(invoke(constructImpl(one), const IrInteger(2)));
  });
}

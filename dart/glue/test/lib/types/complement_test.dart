import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/types/complement.dart';
import 'package:test/test.dart';

import 'helpers.dart';

void main() {
  test('complement inverts membership relative to Any', () {
    final result = run(complementImpl(one));
    expect(membership(result, const [IrInteger(1), IrVoid()]), [false, true]);
  });

  test('complement rejects invalid types', () {
    rejects(complementImpl(const IrVoid()));
  });
}

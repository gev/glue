import 'package:glue/src/eval.dart';
import 'package:glue/src/eval/exception.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/list/sequence.dart';

/// Zip function - combines two lists element-wise into pairs
/// Mirrors Haskell Glue.Lib.List.Zip.zip exactly
Ir zip = IrNativeFunc(zipImpl);

/// Zip function implementation
/// Mirrors Haskell Glue.Lib.List.Zip.zipImpl exactly
Eval<Ir> zipImpl(Ir list1Ir) {
  return Eval.pure(IrNativeFunc(zipWithList1(list1Ir)));
}

/// Helper function for second list argument
/// Mirrors Haskell Glue.Lib.List.Zip.zipWith exactly
Eval<Ir> Function(Ir) zipWithList1(Ir list1) {
  return (Ir list2) => switch ((asList(list1), asList(list2))) {
    (IrVoid(), _) => Eval.pure(IrVoid()),
    (_, IrVoid()) => Eval.pure(IrVoid()),
    (IrList(elements: final e1), IrList(elements: final e2)) => Eval.pure(
      IrList(zipLists(e1.toList(), e2.toList())),
    ),
    _ => throwError(wrongArgumentType(['list', 'list'])),
  };
}

/// Helper function to zip two lists
List<Ir> zipLists(List<Ir> list1, List<Ir> list2) {
  if (list1.isEmpty || list2.isEmpty) {
    return [];
  }
  final pair = IrList([list1[0], list2[0]]);
  return [pair, ...zipLists(list1.sublist(1), list2.sublist(1))];
}

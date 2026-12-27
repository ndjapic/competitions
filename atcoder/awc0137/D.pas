program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #hashset
uses
	generics.collections;
var
	h, w, n, i, r, c: int32;
	d: tdictionary<int32, boolean>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(h, w, n);
	d := tdictionary<int32, boolean>.create;

	for i := 1 to n do begin
		readln(r, c);
		d.addorsetvalue(r - c, true);
	end;

	writeln(d.count);
	d.free;
end.

program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	Generics.Collections;
var
	n, i: int32;
	a, b, key, c, c1, c2, ans: int64;
	d: TDictionary<int64, int64>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);

	d := TDictionary<int64, int64>.Create;

	for i := 1 to n do begin
		readln(a, b);
		inc(b, a shl 30);
		if not d.TryGetValue(b, c) then c := 0;
		d.AddOrSetValue(b, c+1);
	end;

	ans := 0;
	for key in d.Keys do begin
		d.TryGetValue(key, c1);
		a := key shr 30;
		b := key - (a shl 30);
		inc(a, b shl 30);
		if d.TryGetValue(a, c2) then inc(ans, c1 * c2);
	end;

	writeln(ans div 2);
	d.Free;
end.

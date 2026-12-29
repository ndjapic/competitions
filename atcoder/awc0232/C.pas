program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	Generics.Collections;
const
	NN = 300 * 1000;
var
	n, k, i, c: int32;
	ans: int64;
	a: array [1 .. NN] of int32;
	d: TDictionary<int32, int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, k);

	d := TDictionary<int32, int32>.Create;
	ans := 0;

	for i := 1 to n do begin
		read(a[i]);
		if d.TryGetValue(a[i], c) then inc(ans, c);
		if i-k > 0 then begin
			if not d.TryGetValue(a[i-k], c) then c := 0;
			d.AddOrSetValue(a[i-k], c+1);
		end;
	end;
	readln;

	writeln(ans);
	d.Free;
end.

program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	Generics.Collections, Generics.Defaults, Math;
var
	n, m, x, i, k, r, s: int32;
	ans: int64;
	a: TList<int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	Randomize;

	readln(n, k, x);

	a := TList<int32>.Create;
	m := 0;

	for i := 1 to n do begin
		readln(r, s);
		if r <= x then begin
			a.Add(s);
			inc(m);
			a.Exchange(m-1, Random(m));
		end;
	end;
	a.Sort;

	ans := 0;
	k := min(k, m);
	for i := m-k to m-1 do inc(ans, a[i]);

	writeln(ans);
	a.Free;
end.

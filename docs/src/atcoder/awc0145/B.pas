program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	Generics.Defaults, Generics.Collections, Math;
var
	n, i, x: int32;
	s: int64;
	a: TList<int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	Randomize;

	readln(n);

	a := TList<int32>.Create;
	a.Capacity := n;
	s := 0;

	for i := 1 to n do begin
		read(x);
		a.Add(x);
		a.Exchange(i-1, Random(i));
		inc(s, x);
	end;
	readln;

	a.Sort;
	s := (s+1) div 2;

	i := n;
	while s > 0 do begin
		dec(i);
		dec(s, a[i]);
	end;

	writeln(n-i);
	a.Free;
end.

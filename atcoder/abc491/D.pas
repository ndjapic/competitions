program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	Generics.Collections, Generics.Defaults;
var
	n, q, i, j, i0: int32;
	x, d, a0, ans: int64;
	a: TList<int64>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	Randomize;

	readln(n);

	ans := 0;
	a := TList<int64>.Create;

	for i := 0 to n-1 do begin
		read(x);
		inc(ans, x);
		a.Add(x);
		a.Exchange(i, Random(i+1));
	end;
	readln;
	a.Sort;

	i0 := 0;
	a0 := a[0];
	d := 0;
	readln(q);

	for j := 1 to q do begin
		readln(x);
		inc(d, x);
		inc(ans, x * n);

		inc(a0, x);
		if a0 < 0 then begin
			inc(ans, -a0 * (i0+1));
			a0 := 0;
		end;

		while (i0+1 < n) and (a[i0+1] + d < 0) do begin
			inc(i0);
			a[i0] := a[i0] + d;
			inc(ans, -a[i0]);
		end;

		writeln(ans);
	end;
	a.Free;
end.

program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #custom #sort
uses
	Generics.Collections, Generics.Defaults, math;
var
	notc, tci, n, i, x, l, r, ans: int32;
	a: TList<int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	Randomize;
	a := TList<int32>.Create;

	readln(notc);
	for tci := 1 to notc do begin

		readln(n);

		a.Clear;
		for i := 0 to n-1 do begin
			read(x);
			a.add(x-i);
			a.exchange(i, random(i+1));
		end;
		readln;
		a.Sort;

		l := 0;
		ans := 1;
		for r := 1 to n-1 do begin
			if a[r] - a[r-1] > 1 then l := r;
			ans := max(ans, a[r] - a[l] + 1);
		end;

		writeln(ans);

	end;

	a.Free;
end.

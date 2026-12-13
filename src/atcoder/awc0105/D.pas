program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
const
	NN = 150 * 1000;
var
	n, i: int32;
	l, r, t, total, total2, half, ans: int64;
	s, p: array [0 .. NN] of int64;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	randomize;

	readln(n);

	total := 0;
	for i := 1 to n do begin
		readln(s[i], p[i]);
		inc(total, s[i]);
	end;
	total2 := (total + 1) div 2;

	r := 1 shl 30;
	l := -r;
	while r-l > 1 do begin
		t := (r+l) div 2;

		half := 0;
		i := 1;
		while (i <= n) and (half < total2) do begin
			if p[i] < t then inc(half, s[i]);
			inc(i);
		end;

		if half < total2 then
			l := t
		else
			r := t;
	end;
	t := l;

	ans := 0;
	for i := 1 to n do inc(ans, abs(p[i] - t) * s[i]);

	writeln(ans);
end.

program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
const
	NN = 100;
var
	n, m, i, j, t0, t1, d: int32;
	flipped: boolean;
	a: array [1 .. NN, boolean] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, m);

	flipped := false;
	for i := 1 to n do begin
		read(a[i][flipped]);
		a[i][not flipped] := 0;
	end;
	readln;

	t0 := 0;
	for j := 1 to m do begin
		read(t1);
		for i := 1 to n do begin
			d := min(a[i][flipped], t1 - t0);
			dec(a[i][flipped], d);
			inc(a[i][not flipped], d);
		end;
		flipped := not flipped;
		t0 := t1;
	end;
	readln;

	for i := 1 to n-1 do write(a[i][flipped], ' ');
	writeln(a[n][flipped]);
end.

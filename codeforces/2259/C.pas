program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 200 * 1000;
var
	notc, tci, n, i, l1, r1, l, r: int32;
	a: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(notc);
	for tci := 1 to notc do begin

		readln(n);

		l1 := 0;
		r1 := 0;
		l := 0;

		for i := 1 to n do begin
			read(a[i]);
			if a[i] = 1 then begin
				if l1 = 0 then l1 := i;
				r1 := i;
			end else if a[i] = -1 then begin
				if l = 0 then l := i;
				r := i;
			end;
		end;
		readln;

		if l > 0 then begin
			if l1 = r1 then begin
				a[l] := 1;
				a[r] := 1;

				if (l < r) and (l1 > 0) then begin
					if abs(l1 - l) < abs(l1 - r) then
						a[l] := 0
					else
						a[r] := 0;
				end;
			end else begin
				if l < l1 then a[l] := 1;
				if r1 < r then a[r] := 1;
			end;
		end;

		for i := 1 to n do begin
			if a[i] = 1 then
				write('1')
			else
				write('0');

			if i < n then write(' ');
		end;
		writeln;

	end;
end.

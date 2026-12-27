program _E;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #WA
const
	NN = 500 * 1000;
var
	n, i, l, r: int32;
	inv: boolean;
	s: string;
	a: array [-NN .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	randomize;

	readln(n);
	readln(s);

	l := 1;
	r := 0;
	inv := false;

	for i := 1 to n do begin
		case inv of

			false: begin
				inc(r);
				a[r] := i;
			end;

			true: begin
				dec(l);
				a[l] := i;
			end;

		end;
		if s[i] = 'o' then inv := not inv;
	end;

	case inv of

		false: begin
			for i := l to r-1 do write(a[i], ' ');
			writeln(a[r]);
		end;

		true: begin
			for i := r downto l+1 do write(a[i], ' ');
			writeln(a[l]);
		end;

	end;
end.
